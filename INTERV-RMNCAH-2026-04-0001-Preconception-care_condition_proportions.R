# =============================================================================
# INTERV-RMNCAH-2026-04-0001 - Preconception Care Package
# Condition-level case estimates for the specific sub-conditions requested:
#   Folate deficiency anaemia, Obstetrical tetanus, Pre-existing diabetes
#   mellitus in pregnancy, Pre-existing hypertension complicating pregnancy/
#   childbirth/puerperium, Thyroid Disease, Hypertension (general), Sickle
#   Cell, Acquired iron deficiency anaemia due to increased requirement.
# METHOD: Method 1b (Level 4-6 reporting-rate weighting), consistent with the
#         methodology used for INTERV-RMNCAH-2026-04-0006 in this project.
# ICD-11 codes verified against icd11_cleaned.xlsx (project reference table).
# =============================================================================

suppressMessages({ library(tidyverse); library(openxlsx) })

DISEASE_CONFIG <- list(year_start = 2022, year_end = 2025)
safe_div <- function(num, den) ifelse(is.na(den) | den == 0, 0, num / den)

source("master_cleaning.R")

df_dfs <- dfs_df %>%
  mutate(
    number = 1,
    `Organisation unit code` = as.character(`Organisation unit code`),
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    )
  ) %>%
  left_join(facilities_df, by = c("Organisation unit code" = "code")) %>%
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county)
  )

# ICD-11 code map (verified against icd11_cleaned.xlsx):
#   3A02        Folate deficiency anaemia
#   1C14        Obstetrical tetanus
#   JA63.0/.1   Preexisting type 1 / type 2 diabetes mellitus in pregnancy
#   JA20        Preexisting hypertension complicating pregnancy/childbirth/puerperium
#   5A00, 5A02  Hypothyroidism, Thyrotoxicosis (Thyroid Disease)
#   BA00        Hypertension (general, non-pregnancy-specific)
#   3A51        Sickle cell disorders or other haemoglobinopathies
#   3A00.3      Acquired iron deficiency anaemia due to increased requirement
raw <- df_dfs %>%
  filter(grepl("3a00.3|3a02|1c14|ja63.0|ja63.1|ja20|5a00|5a02|ba00|3a51",
               Final_Code, ignore.case = TRUE)) %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end) %>%
  mutate(
    condition = case_when(
      grepl("^3a02", Final_Code, ignore.case = TRUE) ~ "Folate deficiency anaemia",
      grepl("^1c14", Final_Code, ignore.case = TRUE) ~ "Obstetrical tetanus",
      grepl("^ja63\\.0|^ja63\\.1", Final_Code, ignore.case = TRUE) ~ "Pre-existing diabetes mellitus in pregnancy",
      grepl("^ja20", Final_Code, ignore.case = TRUE) ~ "Pre-existing hypertension complicating pregnancy, childbirth or the puerperium",
      grepl("^5a00|^5a02", Final_Code, ignore.case = TRUE) ~ "Thyroid Disease",
      grepl("^ba00", Final_Code, ignore.case = TRUE) ~ "Hypertension",
      grepl("^3a51", Final_Code, ignore.case = TRUE) ~ "Sickle Cell",
      grepl("^3a00\\.3", Final_Code, ignore.case = TRUE) ~ "Acquired iron deficiency anaemia due to increased requirement",
      TRUE ~ "Other"
    )
  ) %>%
  filter(condition != "Other")

cat("Total matching rows:", nrow(raw), "\n")

by_condition <- raw %>%
  group_by(county, Year, condition) %>%
  summarise(cases = sum(number), .groups = "drop") %>%
  left_join(
    weightings %>% dplyr::select(county, `weights by_level_4_6`) %>% filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0))

condition_proportions <- by_condition %>%
  group_by(condition) %>%
  summarise(
    raw_cases = sum(cases, na.rm = TRUE),
    method1b_cases = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(pct_of_total = round(method1b_cases / sum(method1b_cases) * 100, 2)) %>%
  arrange(desc(method1b_cases))

cat("\n=== Method 1b (Level 4-6 weighted) cases per condition ===\n")
print(as.data.frame(condition_proportions))

# -----------------------------------------------------------------------------
# Export to Excel
# -----------------------------------------------------------------------------
OUTPUT_FILE <- file.path("Outputs", paste0("Preconception_Care_Condition_Proportions_",
                                            format(Sys.Date(), "%Y%m%d"), ".xlsx"))
wb <- createWorkbook()
header_style <- createStyle(fgFill = "#1A3C5E", fontColour = "#FFFFFF", textDecoration = "bold",
                             halign = "center", valign = "center", wrapText = TRUE,
                             fontSize = 11, fontName = "Calibri")
addWorksheet(wb, "Condition_Proportions", gridLines = FALSE)
writeDataTable(wb, "Condition_Proportions", condition_proportions, tableStyle = "TableStyleMedium2",
               headerStyle = header_style, withFilter = TRUE, bandedRows = TRUE)
setColWidths(wb, "Condition_Proportions", cols = seq_along(names(condition_proportions)), widths = "auto")
freezePane(wb, "Condition_Proportions", firstRow = TRUE)

metadata <- tibble(
  Parameter = c("Intervention", "Method", "ICD-11 codes used", "Data source", "Date generated"),
  Value = c(
    "INTERV-RMNCAH-2026-04-0001 - Preconception Care Package",
    "Method 1b (Level 4-6 reporting-rate weighting)",
    "3A02; 1C14; JA63.0/.1; JA20; 5A00/5A02; BA00; 3A51; 3A00.3",
    "DHIS2 M&M tracker 2022-2025",
    format(Sys.Date(), "%d %B %Y")
  )
)
addWorksheet(wb, "Metadata", gridLines = FALSE)
writeDataTable(wb, "Metadata", metadata, tableStyle = "TableStyleMedium2", headerStyle = header_style)
setColWidths(wb, "Metadata", cols = 1:2, widths = "auto")

saveWorkbook(wb, OUTPUT_FILE, overwrite = TRUE)
cat("\nSaved:", normalizePath(OUTPUT_FILE), "\n")
