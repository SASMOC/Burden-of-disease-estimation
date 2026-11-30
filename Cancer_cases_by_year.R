# Total cases per year, by cancer and source (tracker, DHIS2/KHIS new + revisit, GLOBOCAN 2024)
suppressMessages({library(dplyr); library(tidyr); library(readxl); library(openxlsx)})

b <- readRDS("Cache/bod_store.rds")
trk <- b %>% mutate(code = tolower(Final_Code),
    cancer = case_when(grepl("^2c82", code) ~ "Prostate", grepl("^2c6", code) ~ "Breast",
                       grepl("^2b9[0-2]", code) ~ "Colorectal", grepl("^2c12", code) ~ "Liver",
                       grepl("^2c77", code) ~ "Cervical")) %>%
  filter(!is.na(cancer), Year >= 2022) %>%
  count(cancer, year = as.character(Year), mode) %>%
  pivot_wider(names_from = mode, values_from = n, values_fill = 0) %>%
  rename(tracker_morbidity = Morbidity, tracker_mortality = Mortality)

kh <- read_excel("data-khis-aggregate-ca.xls") %>% select(year = periodname, matches("(New|Revisit) Cases")) %>%
  mutate(across(-year, as.numeric)) %>% pivot_longer(-year) %>%
  mutate(cancer = sub(" Cancer.*", "", name), type = ifelse(grepl("New", name), "khis_new", "khis_revisit")) %>%
  group_by(cancer, year, type) %>% summarise(n = if (all(is.na(value))) NA_real_ else sum(value, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = type, values_from = n)

out <- full_join(trk, kh, c("cancer", "year")) %>%
  mutate(globocan_2024_cases = ifelse(year == "2024", c(Breast = 5822, Cervical = 4294, Colorectal = 2525,
                                                         Liver = 658, Prostate = 3601)[cancer], NA)) %>%
  filter(year >= 2022) %>% arrange(cancer, year)
print(as.data.frame(out))
tot <- out %>% group_by(year) %>% summarise(across(where(is.numeric), ~ sum(.x, na.rm = TRUE)))
print(as.data.frame(tot))
write.xlsx(list(By_year_cancer = out, Total_five_cancers = tot), "Cancer_cases_by_year.xlsx", overwrite = TRUE)
