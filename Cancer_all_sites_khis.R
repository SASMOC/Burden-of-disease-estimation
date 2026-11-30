# All cancer types reported to DHIS2/KHIS, ranked by new + revisit cases (2025), with GLOBOCAN comparator.
suppressMessages({library(dplyr); library(tidyr); library(readxl); library(openxlsx)})

x <- read_excel("Cancer_types reported_KHIS_aggregate.xls")
sites <- c(Breast = "Breast Cancer", Prostate = "Prostate Cancer", Cervical = "Cervical Cancer",
           Oesophagus = "Oesophagus Cancer", `Other cancers (unspecified)` = "Others type of cancer",
           `Head and neck` = "Head and neck Cancer", Colorectal = "Colorectal Cancer",
           Stomach = "Stomach Cancer", Haematological = "Hematological Cancer", Ovary = "Ovary Cancer",
           Liver = "Liver Cancer", Lung = "Ca of trachea, bronchus and lung", Skin = "Skin Cancers")
tot <- x %>% filter(periodname %in% 2024:2026) %>% select(periodname, all_of(unname(sites))) %>%
  mutate(across(-periodname, as.numeric)) %>% pivot_longer(-periodname, names_to = "col", values_to = "n") %>%
  mutate(cancer = names(sites)[match(col, sites)]) %>% group_by(cancer, periodname) %>%
  summarise(n = sum(n, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = periodname, values_from = n, names_prefix = "new_plus_revisit_")

nr <- read_excel("data-khis-aggregate-ca.xls") %>% filter(periodname == "2025") %>%
  select(matches("(New|Revisit) Cases")) %>% mutate(across(everything(), as.numeric)) %>%
  pivot_longer(everything()) %>%
  mutate(cancer = sub(" Cancer.*", "", name), type = ifelse(grepl("New", name), "new_2025", "revisit_2025")) %>%
  group_by(cancer, type) %>% summarise(n = sum(value, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = type, values_from = n)

glob <- tribble(~cancer, ~globocan_2024_new_cases, ~globocan_sites_included,
  "Breast", 5822, "Breast", "Prostate", 3601, "Prostate", "Cervical", 4294, "Cervix uteri",
  "Oesophagus", 2532, "Oesophagus", "Colorectal", 2525, "Colorectum", "Stomach", 1296, "Stomach",
  "Haematological", 3311, "Leukaemia + NHL + myeloma + Hodgkin",
  "Head and neck", 2443, "Lip/oral, nasopharynx, larynx, hypopharynx, oropharynx, salivary",
  "Ovary", 857, "Ovary", "Liver", 658, "Liver", "Lung", 1017, "Lung",
  "Skin", 485, "Melanoma + Kaposi sarcoma")

out <- tot %>% left_join(nr, "cancer") %>% left_join(glob, "cancer") %>%
  mutate(revisits_per_new_2025 = round(revisit_2025 / new_2025, 1),
         khis_new_share_of_globocan = round(new_2025 / globocan_2024_new_cases, 2)) %>%
  arrange(desc(new_plus_revisit_2025)) %>% mutate(rank = row_number(), .before = 1) %>%
  mutate(pct_of_listed_2025 = round(100 * new_plus_revisit_2025 / sum(new_plus_revisit_2025), 1))
out <- bind_rows(out, out %>% summarise(cancer = "Total listed", across(where(is.numeric) & !matches("rank|pct|per_new|share"), ~ sum(.x, na.rm = TRUE))))
print(as.data.frame(out %>% select(rank, cancer, new_plus_revisit_2024, new_plus_revisit_2025, new_2025, revisit_2025, pct_of_listed_2025)))

notes <- data.frame(Note = c(
 "Source: DHIS2/KHIS aggregate (Cancer_types reported_KHIS_aggregate.xls) - values are new + revisit cases (checked: breast 2025 15,141 = 2,234 new + 12,907 revisit in data-khis-aggregate-ca.xls).",
 "New and revisit are only separately available for breast, cervical, prostate, colorectal and liver (data-khis-aggregate-ca.xls); other sites are combined.",
 "Revisit counts are repeat visits, not patients, so new + revisit overstates the number of people; new cases alone understate incidence (reporting began 2024).",
 "Lung uses the older MOH element and is incomplete; 'Other cancers (unspecified)' is a catch-all, so ranks are indicative.",
 "GLOBOCAN comparator groups sites to match the KHIS categories; 2026 is a partial year."))
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3")
if ("All_cancers_KHIS" %in% names(wb)) removeWorksheet(wb, "All_cancers_KHIS")
addWorksheet(wb, "All_cancers_KHIS"); writeData(wb, "All_cancers_KHIS", out, headerStyle = hs)
writeData(wb, "All_cancers_KHIS", notes, startRow = nrow(out) + 4, headerStyle = hs)
setColWidths(wb, "All_cancers_KHIS", 1:ncol(out), "auto"); freezePane(wb, "All_cancers_KHIS", firstRow = TRUE)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
