# =============================================================================
# National_Delivery_Type_Proportions.R
# Same ICD-11 delivery-type categorization as
# INTERV-NRFH-2026-04-0006_delivery_type_categories.R, but WITHOUT the Level 6
# facility restriction - all facility levels nationally, Method 1b weighted.
# =============================================================================

suppressMessages({ library(tidyverse); library(openxlsx); library(data.table) })

DISEASE_CONFIG <- list(year_start = 2022, year_end = 2025, dw = 0.051, rr = 1)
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
  mutate(`Age years categorical` = fix_age_groups(`Age years categorical`), county = fix_county_names(county))

raw <- df_dfs %>%
  filter(Level3 == "Delivery") %>%
  filter(gender == "female") %>%
  filter(`Age years categorical` %in% c("15-19","20-24","25-29","30-34","35-39","40-44","45-49")) %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end) %>%
  mutate(
    delivery_type = case_when(
      grepl("^jb20\\.0", Final_Code, ignore.case = TRUE) ~ "Spontaneous vertex delivery",
      grepl("^jb20\\.1", Final_Code, ignore.case = TRUE) ~ "Spontaneous breech delivery",
      grepl("^jb20\\.y", Final_Code, ignore.case = TRUE) ~ "Single spontaneous delivery, other specified presentation",
      grepl("^jb20\\.z|^jb20$", Final_Code, ignore.case = TRUE) ~ "Single spontaneous delivery, unspecified",
      grepl("^jb21", Final_Code, ignore.case = TRUE) ~ "Single delivery by forceps or vacuum extractor",
      grepl("^jb22\\.0", Final_Code, ignore.case = TRUE) ~ "Delivery by elective caesarean section",
      grepl("^jb22\\.1", Final_Code, ignore.case = TRUE) ~ "Delivery by emergency caesarean section",
      grepl("^jb22\\.2", Final_Code, ignore.case = TRUE) ~ "Single delivery by caesarean hysterectomy",
      grepl("^jb22\\.z|^jb22$", Final_Code, ignore.case = TRUE) ~ "Single delivery by caesarean section, unspecified",
      grepl("^jb23\\.0", Final_Code, ignore.case = TRUE) ~ "Breech extraction",
      grepl("^jb23\\.1", Final_Code, ignore.case = TRUE) ~ "Other assisted breech delivery",
      grepl("^jb23\\.3", Final_Code, ignore.case = TRUE) ~ "Delivery of viable fetus in abdominal pregnancy",
      grepl("^jb23\\.4", Final_Code, ignore.case = TRUE) ~ "Destructive operation for delivery",
      grepl("^jb23\\.z|^jb23$", Final_Code, ignore.case = TRUE) ~ "Other assisted single delivery, unspecified",
      grepl("^jb24\\.0", Final_Code, ignore.case = TRUE) ~ "Multiple delivery, all spontaneous",
      grepl("^jb24\\.1", Final_Code, ignore.case = TRUE) ~ "Multiple delivery, all by forceps or vacuum extractor",
      grepl("^jb24\\.2", Final_Code, ignore.case = TRUE) ~ "Multiple delivery, all by caesarean section",
      grepl("^jb24\\.3", Final_Code, ignore.case = TRUE) ~ "Multiple delivery by combination of methods with caesarean",
      grepl("^jb24\\.y", Final_Code, ignore.case = TRUE) ~ "Other specified multiple delivery",
      grepl("^jb24\\.z|^jb24$", Final_Code, ignore.case = TRUE) ~ "Multiple delivery, unspecified",
      grepl("^jb2z", Final_Code, ignore.case = TRUE) ~ "Delivery, unspecified",
      TRUE ~ "Other delivery code"
    ),
    delivery_group = case_when(
      grepl("caesarean|hysterectomy", delivery_type, ignore.case = TRUE) ~ "Caesarean section",
      grepl("^Multiple", delivery_type) ~ "Multiple delivery",
      grepl("Spontaneous", delivery_type) ~ "Spontaneous vaginal delivery (SVD)",
      grepl("forceps or vacuum extractor$", delivery_type) ~ "Assisted (forceps/vacuum)",
      TRUE ~ "Other assisted / unspecified"
    )
  )

cat("Total national delivery rows (2022-2025, all facility levels):", nrow(raw), "\n")

by_type_strata <- raw %>%
  group_by(county, Year, `Age years categorical`, `M&MCCoD  Reporting Mode`, delivery_group, delivery_type) %>%
  summarise(cases = sum(number), .groups = "drop") %>%
  left_join(
    weightings %>% dplyr::select(county, `weights by_level_4_6`) %>% filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0))

morbidity_by_type <- by_type_strata %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(delivery_group, delivery_type) %>%
  summarise(cases = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  mutate(yld = cases * DISEASE_CONFIG$dw)

mortality_by_type <- by_type_strata %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(delivery_group, delivery_type) %>%
  summarise(deaths = sum(cases_weighted, na.rm = TRUE), .groups = "drop")

type_burden <- morbidity_by_type %>%
  full_join(mortality_by_type, by = c("delivery_group", "delivery_type")) %>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0))) %>%
  mutate(pct_of_total_cases = round(cases / sum(cases) * 100, 2)) %>%
  arrange(desc(cases))

group_burden <- type_burden %>%
  group_by(delivery_group) %>%
  summarise(cases = sum(cases), deaths = sum(deaths), yld = sum(yld), .groups = "drop") %>%
  mutate(pct_of_total_cases = round(cases / sum(cases) * 100, 2)) %>%
  arrange(desc(cases))

cat("\n=== NATIONAL (all facility levels) delivery-group proportions, Method 1b, 2022-2025 ===\n")
print(as.data.frame(group_burden))
cat("\n=== NATIONAL full delivery-type breakdown ===\n")
print(as.data.frame(type_burden %>% dplyr::select(delivery_group, delivery_type, cases, deaths, yld, pct_of_total_cases)))

# By-year national CS vs SVD proportions
by_year <- by_type_strata %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(Year, delivery_group) %>%
  summarise(cases = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  group_by(Year) %>%
  mutate(pct = round(cases / sum(cases) * 100, 2)) %>%
  ungroup() %>%
  arrange(Year, desc(cases))

cat("\n=== NATIONAL delivery-group proportions by year ===\n")
print(as.data.frame(by_year))

# Export
OUTPUT_FILE <- file.path("Outputs", paste0("National_Delivery_Type_Proportions_", format(Sys.Date(), "%Y%m%d"), ".xlsx"))
wb <- createWorkbook()
header_style <- createStyle(fgFill = "#1A3C5E", fontColour = "#FFFFFF", textDecoration = "bold",
                            halign = "center", valign = "center", wrapText = TRUE, fontSize = 11, fontName = "Calibri")
write_sheet <- function(wb, sheet_name, data_df) {
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)
  writeDataTable(wb, sheet = sheet_name, x = data_df, tableStyle = "TableStyleMedium2",
                headerStyle = header_style, withFilter = TRUE, bandedRows = TRUE)
  setColWidths(wb, sheet_name, cols = seq_along(names(data_df)), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)
}
write_sheet(wb, "National_Group_Summary", group_burden)
write_sheet(wb, "National_Type_Breakdown", type_burden)
write_sheet(wb, "National_By_Year", by_year)
saveWorkbook(wb, OUTPUT_FILE, overwrite = TRUE)
cat("\nSaved:", normalizePath(OUTPUT_FILE), "\n")
