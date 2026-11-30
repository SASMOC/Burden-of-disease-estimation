# =============================================================================
# INTERV-2026-03-30-0005 - Anti-D Serum and Blood Thinner for Expectant Women
# Full per-ICD-condition case estimates (all 6 conditions in the script's own
# icd_category classification, not just the 3 product/sub-category buckets).
# METHOD: Method 1b (Level 4-6 reporting-rate weighting), consistent with the
#         methodology used elsewhere in this project.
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
  left_join(
    facilities_df %>% mutate(keph_level_name = case_when(code == 13939 ~ "Level 6", TRUE ~ keph_level_name)),
    by = c("Organisation unit code" = "code")
  ) %>%
  mutate(`Age years categorical` = fix_age_groups(`Age years categorical`), county = fix_county_names(county))

# Same filter + icd_category classification as the original script
# (INTERV-2026-03-30-0005-Anti-D Serum and Blood Thinner for Expectant Women.R)
Anti_D_Serun_raw_all <- df_dfs %>%
  filter(grepl("ja86.0|ka84|ja61.3|jb41.1|jb42.2|ne80.2", Final_Code, ignore.case = TRUE)) %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end) %>%
  filter(between(`Age years`, 15, 49) & gender == "female") %>%
  mutate(
    icd_category = case_when(
      grepl("jb2", Final_Code, ignore.case = TRUE) ~ "Delivery",
      grepl("JB42.2", Final_Code, ignore.case = TRUE) ~ "JB42.2 - Obstetric blood-clot embolism",
      grepl("JB41.1", Final_Code, ignore.case = TRUE) ~ "JB41.1 - Deep phlebothrombosis in the puerperium",
      grepl("JA61.3", Final_Code, ignore.case = TRUE) ~ "JA61.3 - Deep phlebothrombosis in pregnancy",
      grepl("KA84", Final_Code, ignore.case = TRUE) ~ "KA84 - Haemolytic disease of fetus or newborn",
      grepl("JA86.0", Final_Code, ignore.case = TRUE) ~ "JA86.0 - Maternal care for red cell antibodies - Rh incompatibility",
      grepl("NE80.2", Final_Code, ignore.case = TRUE) ~ "NE80.2 - Rh incompatibility reaction",
      TRUE ~ "Other Anti-D Serum and Blood Thinner for women"
    )
  ) %>%
  filter(!icd_category %in% c("Delivery", "Other Anti-D Serum and Blood Thinner for women"))

cat("Total matching rows:", nrow(Anti_D_Serun_raw_all), "\n")

by_condition <- Anti_D_Serun_raw_all %>%
  group_by(county, Year, icd_category) %>%
  summarise(cases = sum(number), .groups = "drop") %>%
  left_join(
    weightings %>% dplyr::select(county, `weights by_level_4_6`) %>% filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0))

cat("Rows missing Level4-6 weight:", sum(is.na(by_condition$`weights by_level_4_6`)), "of", nrow(by_condition), "\n")

condition_proportions <- by_condition %>%
  group_by(icd_category) %>%
  summarise(
    raw_cases = sum(cases, na.rm = TRUE),
    method1b_cases = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(pct_of_total = round(method1b_cases / sum(method1b_cases) * 100, 2)) %>%
  arrange(desc(method1b_cases))

cat("\n=== Method 1b (Level 4-6 weighted) cases per ICD condition ===\n")
print(as.data.frame(condition_proportions))

# -----------------------------------------------------------------------------
# Export to Excel
# -----------------------------------------------------------------------------
OUTPUT_FILE <- file.path("Outputs", paste0("AntiD_BloodThinner_Condition_Proportions_",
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
    "INTERV-2026-03-30-0005 - Anti-D Serum and Blood Thinner for Expectant Women",
    "Method 1b (Level 4-6 reporting-rate weighting)",
    "JA86.0; KA84; JA61.3; JB41.1; JB42.2; NE80.2",
    "DHIS2 M&M tracker 2022-2025",
    format(Sys.Date(), "%d %B %Y")
  )
)
addWorksheet(wb, "Metadata", gridLines = FALSE)
writeDataTable(wb, "Metadata", metadata, tableStyle = "TableStyleMedium2", headerStyle = header_style)
setColWidths(wb, "Metadata", cols = 1:2, widths = "auto")

saveWorkbook(wb, OUTPUT_FILE, overwrite = TRUE)
cat("\nSaved:", normalizePath(OUTPUT_FILE), "\n")
