# County distribution of five cancers from KHIS aggregate (facility-reported cases).
# Age and sex are NOT available in this source; see notes in the console output.
library(readxl); library(dplyr); library(tidyr)

x <- read_excel("Cancer_types reported_KHIS_aggregate.xls")
site_cols <- c("Breast Cancer", "Cervical Cancer", "Colorectal Cancer",
               "Liver Cancer", "Prostate Cancer")
x[site_cols] <- lapply(x[site_cols], as.numeric)

long <- x %>%
  transmute(year = as.integer(periodname),
            county = sub(" County$", "", organisationunitname),
            across(all_of(site_cols))) %>%
  pivot_longer(all_of(site_cols), names_to = "cancer", values_to = "cases") %>%
  filter(year %in% 2024:2025)          # full years where the breast element is populated

by_county <- long %>%
  group_by(cancer, county) %>%
  summarise(cases = sum(cases, na.rm = TRUE), .groups = "drop") %>%
  group_by(cancer) %>%
  mutate(pct_of_national = round(100 * cases / sum(cases), 1)) %>%
  arrange(cancer, desc(cases))

print(by_county %>% group_by(cancer) %>% slice_head(n = 5), n = 30)
print(by_county %>% group_by(cancer) %>% summarise(national_2024_25 = sum(cases)))
write.csv(by_county, "Cancer_county_distribution_KHIS_2024_2025.csv", row.names = FALSE)
