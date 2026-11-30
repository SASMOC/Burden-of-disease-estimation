# Distinct SHA claimants with a cancer-coded claim (SHA3.parquet, Mar 2025-Jan 2026), by sex, age group, county.
suppressMessages({library(arrow); library(dplyr)})
s <- open_dataset("claims data /SHA3.parquet")
pat <- "(?i)(2C82|2C6|2B9[0-2]|2C12|2C77)"
x <- s %>% select(national_id, gender, age_group, county, month, icd_codes, keph_level) %>%
  filter(grepl(pat, icd_codes)) %>% collect()
cat("matching claim lines:", nrow(x), "\n")
x <- x %>% mutate(cancer = case_when(grepl("(?i)2C82", icd_codes) ~ "Prostate", grepl("(?i)2C6", icd_codes) ~ "Breast",
                                     grepl("(?i)2B9[0-2]", icd_codes) ~ "Colorectal", grepl("(?i)2C12", icd_codes) ~ "Liver",
                                     grepl("(?i)2C77", icd_codes) ~ "Cervical"))
saveRDS(x, "Cache/sha_cancer_claims.rds")
print(x %>% group_by(cancer) %>% summarise(lines = n(), patients = n_distinct(national_id)))
print(sort(unique(x$month))); print(table(x$gender)); print(head(sort(table(x$icd_codes), decreasing = TRUE), 10))
