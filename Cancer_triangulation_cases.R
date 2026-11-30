# Triangulation of annual cancer cases (prostate, breast, colorectal, liver, cervical).
# National anchor  : GLOBOCAN 2024 Kenya (population-based incidence/deaths)
# Lower bounds     : KHIS aggregate new cases (2024-25) and tracker morbidity (2023-25)
# Distribution     : tracker sex x age profile; county = mean of tracker and KHIS county shares
suppressMessages({library(dplyr); library(tidyr); library(readxl); library(openxlsx)})

cancers <- c("Breast", "Cervical", "Colorectal", "Liver", "Prostate")
norm <- function(x) gsub("[^a-z]", "", tolower(sub(" County$", "", x)))
fix_county <- function(x) recode(norm(x), "nairobicity" = "nairobi", .default = norm(x))

# --- 1. Tracker (df_dfs events) -------------------------------------------------
b <- readRDS("Cache/bod_store.rds")
tr <- b %>%
  mutate(code = tolower(Final_Code),
         cancer = case_when(grepl("^2c82", code) ~ "Prostate", grepl("^2c6", code) ~ "Breast",
                            grepl("^2b9[0-2]", code) ~ "Colorectal", grepl("^2c12", code) ~ "Liver",
                            grepl("^2c77", code) ~ "Cervical")) %>%
  filter(!is.na(cancer)) %>%
  transmute(cancer, Year, mode, county = fix_county(county), county_label = county,
            sex = case_when(gender == "female" ~ "Female", gender == "male" ~ "Male"),
            age = recode(age_group, "0 - 1" = "0-4", "1-4" = "0-4"))
print(tr %>% count(Year, mode) %>% pivot_wider(names_from = mode, values_from = n), n = 20)
yrs <- 2023:2025
trm <- tr %>% filter(Year %in% yrs, mode == "Morbidity")
tracker_annual <- trm %>% count(cancer) %>% transmute(cancer, tracker_morb_annual = round(n / length(yrs)))
tracker_death  <- tr %>% filter(Year %in% yrs, mode == "Mortality") %>% count(cancer) %>%
  transmute(cancer, tracker_deaths_annual = round(n / length(yrs)))

# --- 2. KHIS aggregate -----------------------------------------------------------
kh <- read_excel("Cancer_types reported_KHIS_aggregate.xls")
kcols <- c(Breast = "Breast Cancer", Cervical = "Cervical Cancer", Colorectal = "Colorectal Cancer",
           Liver = "Liver Cancer", Prostate = "Prostate Cancer")
khis <- kh %>% filter(periodname %in% c("2024", "2025")) %>%
  transmute(county = fix_county(organisationunitname),
            across(all_of(unname(kcols)), as.numeric)) %>%
  pivot_longer(-county, names_to = "col", values_to = "n") %>%
  mutate(cancer = names(kcols)[match(col, kcols)]) %>%
  group_by(cancer, county) %>% summarise(khis_annual = sum(n, na.rm = TRUE) / 2, .groups = "drop")
khis_nat <- khis %>% group_by(cancer) %>% summarise(khis_annual = round(sum(khis_annual)))

# KHIS/DHIS2 national aggregate, NEW vs REVISIT cases by sex (data-khis-aggregate-ca.xls)
kn <- read_excel("data-khis-aggregate-ca.xls") %>% filter(periodname == "2025") %>%
  select(matches("(New|Revisit) Cases")) %>% mutate(across(everything(), as.numeric)) %>%
  pivot_longer(everything()) %>%
  mutate(cancer = sub(" Cancer.*", "", name),
         type = ifelse(grepl("New", name), "new", "revisit"),
         sex = ifelse(grepl("Female", name), "Female", "Male")) %>%
  group_by(cancer, type, sex) %>% summarise(n = sum(value, na.rm = TRUE), .groups = "drop")
khis_new_nat <- kn %>% group_by(cancer, type) %>% summarise(n = sum(n), .groups = "drop") %>%
  pivot_wider(names_from = type, values_from = n, names_prefix = "khis_") %>%
  rename(khis_new_2025 = khis_new, khis_revisit_2025 = khis_revisit)
khis_sex <- kn %>% filter(type == "new") %>% group_by(cancer) %>%
  mutate(share_sex = n / sum(n)) %>% ungroup() %>% select(cancer, sex, share_sex)

# --- 3. GLOBOCAN 2024 anchor -----------------------------------------------------
glob <- tribble(~cancer, ~globocan_cases, ~globocan_deaths,
                "Breast", 5822, 2882, "Cervical", 4294, 2606, "Prostate", 3601, 2199,
                "Colorectal", 2525, 1481, "Liver", 658, 594)

# --- 4. National triangulation ---------------------------------------------------
nat <- glob %>% left_join(tracker_annual, "cancer") %>% left_join(khis_nat, "cancer") %>%
  left_join(tracker_death, "cancer") %>% left_join(khis_new_nat, "cancer") %>%
  # Tracker = hospital line-list events (strict lower bound). KHIS element = clients reported
  # in MOH registers (may include repeat visits, not strictly new cases) -> upper reference only.
  mutate(tracker_to_globocan = round(tracker_morb_annual / globocan_cases, 2),
         khis_new_to_globocan = round(khis_new_2025 / globocan_cases, 2),
         khis_revisits_per_new = round(khis_revisit_2025 / khis_new_2025, 1),
         tracker_death_to_globocan = round(tracker_deaths_annual / globocan_deaths, 2),
         lower = pmax(khis_new_2025, tracker_morb_annual), central = globocan_cases,
         upper = globocan_cases,
         flag = case_when(khis_new_2025 / globocan_cases >= 0.5 ~ "Reported new cases cover >=50% of GLOBOCAN - sources consistent",
                          TRUE ~ "Reported new cases <50% of GLOBOCAN - under-reporting; GLOBOCAN retained as central"))
print(as.data.frame(nat))

# --- 5. Distribution keys ---------------------------------------------------------
# age profile within sex from tracker; sex split from KHIS new cases (national, removes sex-coding errors)
sexage <- trm %>% filter(!is.na(sex), !is.na(age)) %>% count(cancer, sex, age) %>%
  group_by(cancer, sex) %>% mutate(share_age = n / sum(n)) %>% ungroup() %>% select(-n) %>%
  inner_join(khis_sex, c("cancer", "sex")) %>% mutate(share_sexage = share_age * share_sex) %>%
  group_by(cancer) %>% mutate(share_sexage = share_sexage / sum(share_sexage)) %>% ungroup() %>%
  select(cancer, sex, age, share_sexage)

trc <- trm %>% filter(!is.na(county)) %>% count(cancer, county) %>%
  group_by(cancer) %>% mutate(share_tr = n / sum(n)) %>% ungroup() %>% select(-n)
khc <- khis %>% group_by(cancer) %>% mutate(share_kh = khis_annual / sum(khis_annual)) %>% ungroup() %>% select(-khis_annual)
pop <- read.csv("Population per county,sex,age group.csv") %>% filter(year == 2025) %>%
  group_by(county) %>% summarise(pop2025 = sum(population), .groups = "drop") %>% mutate(county = fix_county(county))
all_counties <- unique(pop$county)
cshare <- expand.grid(cancer = cancers, county = all_counties, stringsAsFactors = FALSE) %>%
  left_join(trc, c("cancer", "county")) %>% left_join(khc, c("cancer", "county")) %>%
  mutate(across(c(share_tr, share_kh), ~ coalesce(.x, 0)),
         share_county = (share_tr + share_kh) / 2) %>%
  group_by(cancer) %>% mutate(share_county = share_county / sum(share_county)) %>% ungroup()
cat("Tracker counties not matched to population list:",
    paste(setdiff(unique(trm$county), all_counties), collapse = ", "), "\n")

# --- 6. Allocate national central estimate ---------------------------------------
alloc <- cshare %>% inner_join(sexage, "cancer", relationship = "many-to-many") %>%
  inner_join(nat %>% select(cancer, lower, central, upper), "cancer") %>%
  mutate(cases = central * share_county * share_sexage,
         cases_lower = lower * share_county * share_sexage,
         cases_upper = upper * share_county * share_sexage) %>%
  left_join(pop, "county") %>%
  select(cancer, county, sex, age, cases, cases_lower, cases_upper, pop2025, share_county, share_sexage)

county_tot <- alloc %>% group_by(cancer, county, pop2025) %>%
  summarise(cases = sum(cases), cases_lower = sum(cases_lower), cases_upper = sum(cases_upper), .groups = "drop") %>%
  mutate(per100k = round(1e5 * cases / pop2025, 1), across(starts_with("cases"), ~ round(.x, 1))) %>%
  arrange(cancer, desc(cases))
sex_tot <- alloc %>% group_by(cancer, sex) %>% summarise(cases = round(sum(cases)), .groups = "drop")
age_tot <- alloc %>% group_by(cancer, age) %>% summarise(cases = round(sum(cases)), .groups = "drop")
print(sex_tot); print(county_tot %>% group_by(cancer) %>% slice_head(n = 3), n = 20)

write.xlsx(list(National_triangulation = nat, By_county = county_tot, By_sex = sex_tot, By_age = age_tot,
                Full_county_sex_age = alloc %>% mutate(across(where(is.numeric), ~ round(.x, 4)))),
           "Cancer_triangulated_cases.xlsx", overwrite = TRUE)
