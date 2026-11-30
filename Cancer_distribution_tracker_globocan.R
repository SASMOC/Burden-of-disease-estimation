# Distribution of prostate, breast, colorectal, liver and cervical cancer in Kenya
# by age, sex and county from the KHIS tracker (df_dfs), benchmarked to GLOBOCAN 2024.
suppressMessages({library(dplyr); library(tidyr); library(openxlsx)})

d <- readRDS("Cache/bod_store.rds")  # tracker events (df_dfs): county, age, sex, ICD-11
cancer_map <- tribble(
  ~cancer,      ~pattern,
  "Prostate",   "^2c82",
  "Breast",     "^2c6",
  "Colorectal", "^2b9[0-2]",
  "Liver",      "^2c12",
  "Cervical",   "^2c77")

tr <- d %>%
  transmute(county, Year, gender,
            age = age_group,
            mode,
            code = tolower(Final_Code)) %>%
  filter(!is.na(code)) %>%
  mutate(cancer = case_when(grepl("^2c82", code) ~ "Prostate",
                            grepl("^2c6", code) ~ "Breast",
                            grepl("^2b9[0-2]", code) ~ "Colorectal",
                            grepl("^2c12", code) ~ "Liver",
                            grepl("^2c77", code) ~ "Cervical")) %>%
  filter(!is.na(cancer))

# Case definition note: records are tracker line-list events (morbidity + mortality)
print(tr %>% count(cancer, code) %>% arrange(cancer, desc(n)), n = 60)

tab <- function(...) tr %>% count(cancer, ..., name = "records") %>%
  group_by(cancer) %>% mutate(pct = round(100 * records / sum(records), 1)) %>% ungroup()
by_sex    <- tab(gender)
by_age    <- tab(age)
by_county <- tab(county)
by_year   <- tab(Year)
by_mode   <- tab(mode)

# GLOBOCAN 2024 Kenya fact sheet (new cases, both sexes; national only)
globocan <- tribble(
  ~cancer, ~globocan_2024_cases, ~globocan_2024_deaths,
  "Breast", 5822, 2882, "Cervical", 4294, 2606, "Prostate", 3601, 2199,
  "Colorectal", 2525, 1481, "Liver", 658, 594) %>%
  mutate(globocan_share_of_five = round(100 * globocan_2024_cases / sum(globocan_2024_cases), 1))
cmp <- tr %>% count(cancer, name = "tracker_records") %>%
  mutate(tracker_share_of_five = round(100 * tracker_records / sum(tracker_records), 1)) %>%
  left_join(globocan, by = "cancer")
print(cmp); print(by_sex, n = 30); print(by_age, n = 100)

write.xlsx(list(Tracker_vs_GLOBOCAN = cmp, By_sex = by_sex, By_age = by_age,
                By_county = by_county, By_year = by_year, By_mode = by_mode),
           "Cancer_distribution_tracker_globocan.xlsx")
