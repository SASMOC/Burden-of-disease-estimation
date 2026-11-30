# IHME GBD 2023 Kenya cancer prevalence (GBD Results Tool export, all ages, both sexes) vs GLOBOCAN 2024.
suppressMessages({library(dplyr); library(openxlsx)})
ihme <- data.frame(
  Cancer = c("Breast", "Cervical", "Prostate", "Colorectal", "Liver", "Total cancers"),
  gbd_cause = c("Breast cancer", "Cervical cancer", "Prostate cancer", "Colon and rectum cancer", "Liver cancer", "Total cancers"),
  gbd2023_prevalence = c(72436.76, 57204.28, 11809.85, 9569.14, 1712.74, 238840.95),
  gbd2023_lower = c(54865.46, 34736.54, 7574.05, 7171.07, 1181.68, 193483.12),
  gbd2023_upper = c(93881.46, 87070.74, 17377.75, 12084.43, 2456.97, 298417.78),
  globocan2024_5yr_prevalence = c(13271, 11794, 6198, 5232, 951, 76165))
ihme$gbd_to_globocan_ratio <- round(ihme$gbd2023_prevalence / ihme$globocan2024_5yr_prevalence, 1)
ihme[c("gbd2023_prevalence", "gbd2023_lower", "gbd2023_upper")] <- lapply(ihme[c("gbd2023_prevalence", "gbd2023_lower", "gbd2023_upper")], round)
deaths <- data.frame(Cancer = c("Oesophagus", "Breast", "Cervical", "Stomach", "Prostate", "Colorectal", "Liver"),
  gbd2023_pct_of_cancer_deaths = c(14.8, 13.3, 10.5, 9.3, 7.1, NA, NA),
  globocan2024_pct_of_cancer_deaths = c(10.3, 12.6, 11.4, 4.6, 9.6, 6.5, 2.6))
deaths$difference_pp <- deaths$gbd2023_pct_of_cancer_deaths - deaths$globocan2024_pct_of_cancer_deaths
notes <- data.frame(Note = c(
  "Prevalence: IHME GBD 2023 Results Tool export (Kenya, all ages, both sexes, 2023, number, with 95% uncertainty interval). Provided by the project team.",
  "GBD prevalence counts all people living with the cancer within GBD's modelled post-diagnosis window; GLOBOCAN counts 5-year prevalence only, so GBD is expected to be higher. The ratio is a definitional gap, not an error in either source.",
  "Death shares (lower table) are secondary: quoted in Business Daily, 24 Sep 2025, from the GBD Cancer Collaborators 2023 analysis.",
  "Still needed from the GBD Results Tool: incidence, deaths and DALYs (and sex, age, county splits) for the same causes."))
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
if ("IHME_GBD" %in% names(wb)) removeWorksheet(wb, "IHME_GBD")
addWorksheet(wb, "IHME_GBD")
writeData(wb, "IHME_GBD", "IHME GBD 2023 prevalence, Kenya", startRow = 1)
writeData(wb, "IHME_GBD", ihme, startRow = 2, headerStyle = hs)
writeData(wb, "IHME_GBD", "GBD 2023 share of cancer deaths (secondary source)", startRow = 11)
writeData(wb, "IHME_GBD", deaths, startRow = 12, headerStyle = hs)
writeData(wb, "IHME_GBD", notes, startRow = 22, headerStyle = hs)
setColWidths(wb, "IHME_GBD", 1:7, 24)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
print(ihme)
