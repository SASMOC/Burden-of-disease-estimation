# =============================================================================
# INTERV-NRFH-2026-04-0006 - Maternity - Delivery Tariffs (Level 6)
# Full delivery-type categorization: cases, deaths, YLD, YLL, DALYs, and
# proportions PER ICD-11 DELIVERY SUB-TYPE, restricted to the six Level 6
# facility codes used in the original deliveries_level6.R script.
# METHOD: Method 1b (Level 4-6 reporting-rate weighting), consistent with the
#         methodology used elsewhere in this project.
#
# NOTE ON SCOPE: this categorizes deliveries by the REAL ICD-11 delivery
# sub-types actually present in the DHIS2 M&M tracker (spontaneous vertex/
# breech, elective/emergency CS, forceps/vacuum, multiple delivery, etc).
# It does NOT reproduce the six SHA tariff line items (Induction of Labour,
# Singleton, Twins, Vacuum-disposable, Vacuum-reusable KIWI cup) - those come
# from a registered/claims data source, not ICD-11 coding, and are not
# derivable from this tracker (established earlier: only CS % is computable
# from the KHIS MOH 711 register; Twins has no reliable source at all).
# =============================================================================

suppressMessages({ library(tidyverse); library(openxlsx); library(data.table) })

DISEASE_CONFIG <- list(
  year_start = 2022,
  year_end = 2025,
  dw = 0.051,   # same DW used in the original deliveries_level6.R script
  rr = 1
)
safe_div <- function(num, den) ifelse(is.na(den) | den == 0, 0, num / den)
poisson_ci <- function(n, alpha = 0.05) {
  if (n == 0) return(list(lo = 0, hi = qchisq(1 - alpha, 2) / 2))
  list(lo = qchisq(alpha / 2, 2 * n) / 2, hi = qchisq(1 - alpha / 2, 2 * (n + 1)) / 2)
}
fmt_n <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ",")
fmt_ci_n <- function(est, lo, hi) paste0(fmt_n(est), " (", fmt_n(lo), " - ", fmt_n(hi), ")")

LEVEL6_FACILITY_CODES <- c("13023", "24979", "13076", "13939", "25045", "15204")

source("master_cleaning.R")

# -----------------------------------------------------------------------------
# Population + life expectancy (reproductive-age women, national)
# -----------------------------------------------------------------------------
life_expectancy <- fread("https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv") %>%
  filter(sex == "female" & age_group %in% c("15-19","20-24","25-29","30-34","35-39","40-44","45-49"))

population1 <- life_expectancy %>%
  mutate(county = case_when(county == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet", TRUE ~ county)) %>%
  group_by(county, year_le, age_group, sex) %>%
  summarise(pop = sum(population, na.rm = TRUE), life_expectancy = first(life_expectancy), .groups = "drop")

national_pop_age <- population1 %>%
  group_by(year_le, age_group) %>%
  summarise(
    population = sum(pop, na.rm = TRUE),
    life_expectancy = weighted.mean(life_expectancy, w = pop, na.rm = TRUE),
    .groups = "drop"
  )
total_population <- sum(national_pop_age$population, na.rm = TRUE)

# -----------------------------------------------------------------------------
# Raw data extraction - Level 6 facilities only, Delivery records
# -----------------------------------------------------------------------------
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

# ICD-11 delivery sub-type map (verified against icd11_cleaned.xlsx /
# Final_Code, Level4, Level5 hierarchy actually present in the tracker):
raw <- df_dfs %>%
  filter(Level3 == "Delivery") %>%
  filter(`Organisation unit code` %in% LEVEL6_FACILITY_CODES) %>%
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

cat("Total Level 6 delivery rows (2022-2025):", nrow(raw), "\n")
cat("\nBy delivery type (raw records):\n")
print(as.data.frame(raw %>% count(delivery_type, sort = TRUE)))

# -----------------------------------------------------------------------------
# Method 1b (Level 4-6 weighted) cases and deaths, per delivery type
# -----------------------------------------------------------------------------
by_type_strata <- raw %>%
  group_by(county, Year, `Age years categorical`, `M&MCCoD  Reporting Mode`, delivery_group, delivery_type) %>%
  summarise(cases = sum(number), .groups = "drop") %>%
  left_join(
    weightings %>% dplyr::select(county, `weights by_level_4_6`) %>% filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0))

cat("\nRows missing Level4-6 weight:", sum(is.na(by_type_strata$`weights by_level_4_6`)),
    "of", nrow(by_type_strata), "\n")

morbidity_by_type <- by_type_strata %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(delivery_group, delivery_type, `Age years categorical`, Year) %>%
  summarise(cases = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(national_pop_age, by = c("Year" = "year_le", "Age years categorical" = "age_group")) %>%
  mutate(yld = cases * DISEASE_CONFIG$dw)

mortality_by_type <- by_type_strata %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(delivery_group, delivery_type, `Age years categorical`, Year) %>%
  summarise(deaths = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(national_pop_age, by = c("Year" = "year_le", "Age years categorical" = "age_group")) %>%
  mutate(yll = deaths * life_expectancy)

type_burden <- morbidity_by_type %>%
  group_by(delivery_group, delivery_type) %>%
  summarise(cases = sum(cases, na.rm = TRUE), yld = sum(yld, na.rm = TRUE), .groups = "drop") %>%
  full_join(
    mortality_by_type %>% group_by(delivery_group, delivery_type) %>%
      summarise(deaths = sum(deaths, na.rm = TRUE), yll = sum(yll, na.rm = TRUE), .groups = "drop"),
    by = c("delivery_group", "delivery_type")
  ) %>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0))) %>%
  mutate(
    dalys = yld + yll,
    pct_of_total_cases = round(cases / sum(cases) * 100, 2)
  ) %>%
  arrange(desc(cases))

# Group-level roll-up (SVD vs CS vs Multiple vs Assisted)
group_burden <- type_burden %>%
  group_by(delivery_group) %>%
  summarise(cases = sum(cases), deaths = sum(deaths), yld = sum(yld), yll = sum(yll),
            dalys = sum(dalys), .groups = "drop") %>%
  mutate(pct_of_total_cases = round(cases / sum(cases) * 100, 2)) %>%
  arrange(desc(cases))

cat("\n=== Delivery-group summary (Method 1b) ===\n")
print(as.data.frame(group_burden))
cat("\n=== Full delivery-type breakdown (Method 1b) ===\n")
print(as.data.frame(type_burden %>% dplyr::select(delivery_group, delivery_type, cases, deaths,
                                                    yld, yll, dalys, pct_of_total_cases)))

# 95% CI per type (exact Poisson)
type_burden_ci <- type_burden %>%
  rowwise() %>%
  mutate(ci_cases = list(poisson_ci(cases)), ci_deaths = list(poisson_ci(deaths))) %>%
  ungroup() %>%
  mutate(
    Cases_CI = fmt_ci_n(cases, sapply(ci_cases, `[[`, "lo"), sapply(ci_cases, `[[`, "hi")),
    Deaths_CI = fmt_ci_n(deaths, sapply(ci_deaths, `[[`, "lo"), sapply(ci_deaths, `[[`, "hi"))
  ) %>%
  dplyr::select(-ci_cases, -ci_deaths)

# -----------------------------------------------------------------------------
# Export to Excel
# -----------------------------------------------------------------------------
OUTPUT_FILE <- file.path("Outputs", paste0("Delivery_Type_Categories_Level6_",
                                            format(Sys.Date(), "%Y%m%d"), ".xlsx"))
wb <- createWorkbook()
header_style <- createStyle(fgFill = "#1A3C5E", fontColour = "#FFFFFF", textDecoration = "bold",
                             halign = "center", valign = "center", wrapText = TRUE,
                             fontSize = 11, fontName = "Calibri")
write_sheet <- function(wb, sheet_name, data_df) {
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)
  writeDataTable(wb, sheet = sheet_name, x = data_df, tableStyle = "TableStyleMedium2",
                 headerStyle = header_style, withFilter = TRUE, bandedRows = TRUE)
  setColWidths(wb, sheet_name, cols = seq_along(names(data_df)), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)
}

write_sheet(wb, "Delivery_Group_Summary", group_burden)
write_sheet(wb, "Delivery_Type_Breakdown", type_burden)
write_sheet(wb, "Delivery_Type_with_CI", type_burden_ci)
write_sheet(wb, "Raw_Records_by_Type", raw %>% count(delivery_group, delivery_type, sort = TRUE))

metadata <- tibble(
  Parameter = c("Intervention", "Facility scope", "Method", "Disability Weight",
                "ICD-11 codes used", "Data source", "Time Period", "Date generated"),
  Value = c(
    "INTERV-NRFH-2026-04-0006 - Maternity - Delivery Tariffs (Level 6)",
    paste("Level 6 facilities only, org unit codes:", paste(LEVEL6_FACILITY_CODES, collapse = ", ")),
    "Method 1b (Level 4-6 reporting-rate weighting)",
    as.character(DISEASE_CONFIG$dw),
    "JB20.x (spontaneous); JB21 (forceps/vacuum); JB22.x (caesarean); JB23.x (other assisted); JB24.x (multiple); JB2Z (unspecified)",
    "DHIS2 M&M tracker 2022-2025",
    paste(DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end),
    format(Sys.Date(), "%d %B %Y")
  )
)
write_sheet(wb, "Metadata", metadata)

saveWorkbook(wb, OUTPUT_FILE, overwrite = TRUE)
cat("\nSaved:", normalizePath(OUTPUT_FILE), "\n")
