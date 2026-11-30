# =============================================================================
# INTERV-RMNCAH-2026-04-0001 - Preconception Care Package
# COMPLETE per-condition burden of disease (Cases, Deaths, YLD, YLL, DALYs,
# Prevalence, Mortality rate, DALY rate, Proportions) - Method 1b (Level 4-6
# reporting-rate weighting), matching the methodology used elsewhere in this
# project (e.g. INTERV-RMNCAH-2026-04-0006).
#
# This uses the FULL, complete ICD-11 code set actually present in the raw
# tracker data for this intervention (verified against icd11_cleaned.xlsx and
# against what INTERV-RMNCAH-2026-04-0001-Preconception-care.R's own active
# filter regex (line 241) pulls) - 16 conditions, not just the subset named
# in conversation. Two codes present in that script's DISEASE_CONFIG$code_pattern
# documentation (jb64.0, jb63.4) but missing from its actual executed filter
# regex are included here for completeness (confirmed present in the tracker:
# jb64.0 = 4,106 rows, jb63.4 = 10 rows).
# =============================================================================

suppressMessages({ library(tidyverse); library(openxlsx); library(data.table) })

colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")

DISEASE_CONFIG <- list(
  year_start = 2022,
  year_end = 2025,
  dw = 0.0051,   # same flat disability weight used in the original script
  rr = 1.0
)
safe_div <- function(num, den) ifelse(is.na(den) | den == 0, 0, num / den)
poisson_ci <- function(n, alpha = 0.05) {
  if (n == 0) return(list(lo = 0, hi = qchisq(1 - alpha, 2) / 2))
  list(lo = qchisq(alpha / 2, 2 * n) / 2, hi = qchisq(1 - alpha / 2, 2 * (n + 1)) / 2)
}
fmt_n  <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ",")
fmt_ci_n <- function(est, lo, hi) paste0(fmt_n(est), " (", fmt_n(lo), " - ", fmt_n(hi), ")")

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

national_pop_year <- national_pop_age %>%
  group_by(year_le) %>%
  summarise(population_total = sum(population, na.rm = TRUE), .groups = "drop")

# -----------------------------------------------------------------------------
# Raw data extraction - full 16-condition code set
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

# ICD-11 code map (verified against icd11_cleaned.xlsx):
#   3A02        Folate deficiency anaemia
#   3A00.3      Acquired iron deficiency anaemia due to increased requirement
#   JB64.0      Infectious or parasitic diseases complicating pregnancy/childbirth/puerperium
#   5B5E        Nutritional deficiency (general)
#   1C14        Obstetrical tetanus
#   1C15        Tetanus neonatorum
#   JB63.4      Subinvolution of uterus
#   JA63.0/.1   Preexisting type 1 / type 2 diabetes mellitus in pregnancy
#   JA20        Preexisting hypertension complicating pregnancy/childbirth/puerperium
#   5A00, 5A02  Hypothyroidism, Thyrotoxicosis (Thyroid Disease)
#   5A10, 5A11  Type 1 / Type 2 diabetes mellitus (general, non-pregnancy-specific)
#   BA00        Hypertension (general, non-pregnancy-specific)
#   3A51        Sickle cell disorders or other haemoglobinopathies
#   BD71        Deep vein thrombosis (general)
#   JA61.3      Deep phlebothrombosis in pregnancy
raw <- df_dfs %>%
  filter(grepl("jb64\\.0|3a00\\.3|3a02|5b5e|1c14|1c15|jb63\\.4|ja63\\.0|ja63\\.1|ja20|5a00|5a02|5a10|5a11|ba00|3a51|bd71|ja61\\.3",
               Final_Code, ignore.case = TRUE)) %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end) %>%
  filter(between(`Age years`, 15, 49) & gender == "female") %>%
  mutate(
    condition = case_when(
      grepl("^jb64\\.0", Final_Code, ignore.case = TRUE) ~ "Infectious/parasitic diseases complicating pregnancy (JB64.0)",
      grepl("^3a02", Final_Code, ignore.case = TRUE) ~ "Folate deficiency anaemia",
      grepl("^3a00\\.3", Final_Code, ignore.case = TRUE) ~ "Acquired iron deficiency anaemia due to increased requirement",
      grepl("^5b5e", Final_Code, ignore.case = TRUE) ~ "Nutritional deficiency (general)",
      grepl("^1c14", Final_Code, ignore.case = TRUE) ~ "Obstetrical tetanus",
      grepl("^1c15", Final_Code, ignore.case = TRUE) ~ "Tetanus neonatorum",
      grepl("^jb63\\.4", Final_Code, ignore.case = TRUE) ~ "Subinvolution of uterus",
      grepl("^ja63\\.0|^ja63\\.1", Final_Code, ignore.case = TRUE) ~ "Pre-existing diabetes mellitus in pregnancy",
      grepl("^ja20", Final_Code, ignore.case = TRUE) ~ "Pre-existing hypertension complicating pregnancy, childbirth or the puerperium",
      grepl("^5a00|^5a02", Final_Code, ignore.case = TRUE) ~ "Thyroid Disease",
      grepl("^5a10|^5a11", Final_Code, ignore.case = TRUE) ~ "Diabetes Mellitus (general)",
      grepl("^ba00", Final_Code, ignore.case = TRUE) ~ "Hypertension (general)",
      grepl("^3a51", Final_Code, ignore.case = TRUE) ~ "Sickle Cell",
      grepl("^bd71", Final_Code, ignore.case = TRUE) ~ "Deep Vein Thrombosis (general)",
      grepl("^ja61\\.3", Final_Code, ignore.case = TRUE) ~ "Deep phlebothrombosis in pregnancy",
      TRUE ~ "Other"
    )
  ) %>%
  filter(condition != "Other")

cat("Total matching rows:", nrow(raw), "\n")
cat("\nConditions found:\n")
print(as.data.frame(raw %>% count(condition, sort = TRUE)))

# -----------------------------------------------------------------------------
# Method 1b (Level 4-6 weighted) cases and deaths, per condition
# -----------------------------------------------------------------------------
by_condition_strata <- raw %>%
  group_by(county, Year, `Age years categorical`, `M&MCCoD  Reporting Mode`, condition) %>%
  summarise(cases = sum(number), .groups = "drop") %>%
  left_join(
    weightings %>% dplyr::select(county, `weights by_level_4_6`) %>% filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0))

cat("\nRows missing Level4-6 weight:", sum(is.na(by_condition_strata$`weights by_level_4_6`)),
    "of", nrow(by_condition_strata), "\n")

morbidity_by_condition <- by_condition_strata %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(condition, `Age years categorical`, Year) %>%
  summarise(cases = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(national_pop_age, by = c("Year" = "year_le", "Age years categorical" = "age_group")) %>%
  mutate(prevalence = safe_div(cases, population) * 1e5, yld = cases * DISEASE_CONFIG$dw)

mortality_by_condition <- by_condition_strata %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(condition, `Age years categorical`, Year) %>%
  summarise(deaths = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(national_pop_age, by = c("Year" = "year_le", "Age years categorical" = "age_group")) %>%
  mutate(mortality_rate = safe_div(deaths, population) * 1e5, yll = deaths * life_expectancy)

condition_burden <- morbidity_by_condition %>%
  group_by(condition) %>%
  summarise(cases = sum(cases, na.rm = TRUE), yld = sum(yld, na.rm = TRUE), .groups = "drop") %>%
  full_join(
    mortality_by_condition %>% group_by(condition) %>%
      summarise(deaths = sum(deaths, na.rm = TRUE), yll = sum(yll, na.rm = TRUE), .groups = "drop"),
    by = "condition"
  ) %>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0))) %>%
  mutate(
    dalys = yld + yll,
    prevalence_per_100k = round(safe_div(cases, total_population) * 1e5, 2),
    mortality_per_100k = round(safe_div(deaths, total_population) * 1e5, 2),
    daly_rate_per_100k = round(safe_div(dalys, total_population) * 1e5, 2),
    pct_of_total_cases = round(cases / sum(cases) * 100, 2)
  ) %>%
  arrange(desc(cases))

# 95% CI per condition (exact Poisson)
condition_burden_ci <- condition_burden %>%
  rowwise() %>%
  mutate(
    ci_cases = list(poisson_ci(cases)),
    ci_deaths = list(poisson_ci(deaths))
  ) %>%
  ungroup() %>%
  mutate(
    Cases_CI = fmt_ci_n(cases, sapply(ci_cases, `[[`, "lo"), sapply(ci_cases, `[[`, "hi")),
    Deaths_CI = fmt_ci_n(deaths, sapply(ci_deaths, `[[`, "lo"), sapply(ci_deaths, `[[`, "hi"))
  ) %>%
  dplyr::select(-ci_cases, -ci_deaths)

cat("\n=== Complete per-condition burden of disease (Method 1b) ===\n")
print(as.data.frame(condition_burden %>%
  dplyr::select(condition, cases, deaths, yld, yll, dalys, prevalence_per_100k,
                mortality_per_100k, daly_rate_per_100k, pct_of_total_cases)))

# -----------------------------------------------------------------------------
# ADDED 2026-08-25: Annual (per-year) burden by condition, not just the
# 2022-2025 pooled totals above. Reuses morbidity_by_condition /
# mortality_by_condition, which already carry Year granularity.
# -----------------------------------------------------------------------------
condition_burden_by_year <- morbidity_by_condition %>%
  group_by(condition, Year) %>%
  summarise(cases = sum(cases, na.rm = TRUE), yld = sum(yld, na.rm = TRUE), .groups = "drop") %>%
  full_join(
    mortality_by_condition %>% group_by(condition, Year) %>%
      summarise(deaths = sum(deaths, na.rm = TRUE), yll = sum(yll, na.rm = TRUE), .groups = "drop"),
    by = c("condition", "Year")
  ) %>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0))) %>%
  mutate(dalys = round(yld + yll, 1)) %>%
  left_join(national_pop_year, by = c("Year" = "year_le")) %>%
  mutate(
    prevalence_per_100k = round(safe_div(cases, population_total) * 1e5, 2),
    mortality_per_100k = round(safe_div(deaths, population_total) * 1e5, 2),
    daly_rate_per_100k = round(safe_div(dalys, population_total) * 1e5, 2)
  ) %>%
  dplyr::select(condition, Year, cases, deaths, yld, yll, dalys, prevalence_per_100k,
                mortality_per_100k, daly_rate_per_100k) %>%
  arrange(condition, Year)

cat("\n=== Annual burden by condition (2022-2025) ===\n")
print(as.data.frame(condition_burden_by_year))

# Bar chart - cases per condition, one facet/color per year
p_annual <- ggplot(condition_burden_by_year, aes(x = reorder(condition, cases, sum), y = cases, fill = factor(Year))) +
  geom_col(position = "dodge", width = 0.75) +
  coord_flip() +
  scale_fill_manual(values = colors_cema[c(1, 2, 3, 4)], name = "Year") +
  labs(
    title = "Preconception Care Package - Annual Cases by Condition",
    subtitle = "Method 1b (Level 4-6 weighted), 2022-2025",
    x = NULL, y = "Cases",
    caption = "Source: DHIS2 M&M tracker. INTERV-RMNCAH-2026-04-0001."
  ) +
  theme_minimal(base_size = 14) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 17),
        plot.subtitle = element_text(size = 12, color = "grey40"),
        plot.caption = element_text(size = 9, color = "grey50", hjust = 0),
        legend.position = "top")

dir.create("Outputs/Plots/Preconception_Care", showWarnings = FALSE, recursive = TRUE)
ggsave("Outputs/Plots/Preconception_Care/Annual_Cases_by_Condition.png", p_annual, width = 12, height = 9, dpi = 300)
cat("\nSaved: Outputs/Plots/Preconception_Care/Annual_Cases_by_Condition.png\n")

# -----------------------------------------------------------------------------
# Export to Excel
# -----------------------------------------------------------------------------
OUTPUT_FILE <- file.path("Outputs", paste0("Preconception_Care_Full_BoD_by_Condition_",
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

write_sheet(wb, "Condition_Burden", condition_burden)
write_sheet(wb, "Condition_Burden_with_CI", condition_burden_ci)
write_sheet(wb, "Condition_Burden_by_Year", condition_burden_by_year)
write_sheet(wb, "Raw_Records_by_Condition", raw %>% count(condition, sort = TRUE))

metadata <- tibble(
  Parameter = c("Intervention", "Method", "Disability Weight", "RR", "Life Expectancy Source",
                "ICD-11 codes used", "Data source", "Time Period", "Date generated"),
  Value = c(
    "INTERV-RMNCAH-2026-04-0001 - Preconception Care Package",
    "Method 1b (Level 4-6 reporting-rate weighting)",
    as.character(DISEASE_CONFIG$dw),
    as.character(DISEASE_CONFIG$rr),
    "CEMA warehouse (national, reproductive-age female, by county/year/age)",
    "JB64.0; 3A00.3; 3A02; 5B5E; 1C14; 1C15; JB63.4; JA63.0; JA63.1; JA20; 5A00; 5A02; 5A10; 5A11; BA00; 3A51; BD71; JA61.3",
    "DHIS2 M&M tracker 2022-2025",
    paste(DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end),
    format(Sys.Date(), "%d %B %Y")
  )
)
write_sheet(wb, "Metadata", metadata)

saveWorkbook(wb, OUTPUT_FILE, overwrite = TRUE)
cat("\nSaved:", normalizePath(OUTPUT_FILE), "\n")
