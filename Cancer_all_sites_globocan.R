# All cancer sites in Kenya, descending by new cases (GLOBOCAN 2024 Kenya fact sheet, IARC)
suppressMessages({library(dplyr); library(stringr); library(openxlsx)})
txt <- strsplit(pdftools::pdf_text("GLOBOCAN_2024_Kenya_fact_sheet.pdf")[2], "\n")[[1]]
txt <- gsub("(?<=\\d) (?=\\d{3}\\b)", "", txt, perl = TRUE)          # 5 822 -> 5822
rows <- str_match(trimws(txt),
  "^([A-Za-z][A-Za-z ,/-]+?)\\s{2,}(\\d+)\\s+(\\d+)\\s+([\\d.]+)\\s+([\\d.]+)\\s+(\\d+)\\s+(\\d+)\\s+([\\d.]+)\\s+([\\d.]+)\\s+(\\d+)\\s+([\\d.]+)$")
rows <- rows[!is.na(rows[, 1]), , drop = FALSE]
all <- data.frame(cancer = rows[, 2], new_cases = as.numeric(rows[, 3]), pct_of_all_cancers = as.numeric(rows[, 5]),
                  cumulative_risk_incidence = as.numeric(rows[, 6]), deaths = as.numeric(rows[, 7]),
                  pct_of_all_deaths = as.numeric(rows[, 9]), prevalent_5yr = as.numeric(rows[, 11]),
                  stringsAsFactors = FALSE) %>%
  arrange(desc(new_cases)) %>%
  mutate(rank = row_number(), cum_pct = round(cumsum(new_cases) / 35867 * 100, 1),
         in_request = cancer %in% c("Breast", "Cervix uteri", "Prostate", "Colorectum", "Liver"))
other <- data.frame(cancer = "All other sites (not listed)", new_cases = 35867 - sum(all$new_cases),
                    deaths = 22888 - sum(all$deaths), prevalent_5yr = 76165 - sum(all$prevalent_5yr))
print(as.data.frame(all %>% select(rank, cancer, new_cases, pct_of_all_cancers, deaths, cum_pct))); print(other)
sex <- bind_rows(
  data.frame(sex = "Male", rank = 1:5, cancer = c("Prostate", "Oesophagus", "Colorectum", "Stomach", "Leukaemia"),
             new_cases = c(3601, 1389, 1161, 691, 630)),
  data.frame(sex = "Female", rank = 1:5, cancer = c("Breast", "Cervix uteri", "Colorectum", "Oesophagus", "Ovary"),
             new_cases = c(5822, 4294, 1364, 1143, 857)),
  data.frame(sex = c("Male", "Female"), rank = NA, cancer = "All other sites", new_cases = c(6442, 8473)))
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3")
for (n in c("All_cancers_Kenya", "Top5_by_sex")) if (n %in% names(wb)) removeWorksheet(wb, n)
addWorksheet(wb, "All_cancers_Kenya"); writeData(wb, "All_cancers_Kenya", bind_rows(all, other), headerStyle = hs)
setColWidths(wb, "All_cancers_Kenya", 1:9, "auto"); freezePane(wb, "All_cancers_Kenya", firstRow = TRUE)
addWorksheet(wb, "Top5_by_sex"); writeData(wb, "Top5_by_sex", sex, headerStyle = hs); setColWidths(wb, "Top5_by_sex", 1:4, "auto")
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
