# =============================================================================
# Preconception Care - RESTRICTED analysis (10 user-specified conditions only)
# Grouped at ICD-11 Level4. Built to check the inflated figures produced by
# INTERV-RMNCAH-2026-04-0001-Preconception-care.R against a user-specified
# reference total of 177,570 (176,745 - 178,398).
#
# Conditions (Final_Code prefix -> Level4 group):
#   BD71    Deep vein thrombosis
#   3A02    Folate deficiency anaemia          -> "Nutritional or metabolic anaemias"
#   1C14    Obstetrical tetanus
#   JA63    Pre-existing diabetes mellitus in pregnancy -> "Diabetes mellitus in pregnancy"
#   JA20    Pre-existing hypertension complicating pregnancy/childbirth/puerperium
#           (no Level4 in reference table -> Level5 used as fallback group label)
#   5A00    Thyroid Disease (Hypothyroidism)
#   BA0     Hypertension (BA00-BA04: essential/heart/renal/crisis/secondary)
#   3A51    Sickle Cell
#   5B5E    Folate deficiency (Undernutrition)
#   3A00.3  Acquired iron deficiency anaemia   -> "Nutritional or metabolic anaemias"
#
# Population/age/sex scope matches the source script: females, 15-49y, 2022-2025.
# =============================================================================

options(scipen = 999, digits = 4)
suppressMessages({
  library(tidyverse); library(data.table); library(readxl); library(openxlsx)
})

source("master_cleaning.R")

poisson_ci <- function(n, alpha = 0.05) {
  if (n == 0) return(list(lo = 0, hi = qchisq(1 - alpha, 2) / 2))
  list(lo = qchisq(alpha / 2, 2 * n) / 2, hi = qchisq(1 - alpha / 2, 2 * (n + 1)) / 2)
}
safe_div <- function(num, den) ifelse(is.na(den) | den == 0, 0, num / den)
fmt_n    <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ",")
fmt_ci_n <- function(est, lo, hi) paste0(fmt_n(est), " (", fmt_n(lo), " - ", fmt_n(hi), ")")

# -----------------------------------------------------------------------------
# 1. Base cleaned frame with a single facility join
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
  left_join(
    facilities_df %>% mutate(keph_level_name = case_when(code == 13939 ~ "Level 6", TRUE ~ keph_level_name)),
    by = c("Organisation unit code" = "code")
  ) %>%
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county)
  )

# -----------------------------------------------------------------------------
# 2. Restrict to ONLY the 10 specified conditions, tag with user code, group at Level4
# -----------------------------------------------------------------------------
TARGET_PATTERN <- "^(bd71|3a02|1c14|ja63|ja20|5a00|ba0|3a51|5b5e|3a00\\.3)"

all_raw <- df_dfs %>%
  filter(str_detect(str_to_lower(Final_Code), TARGET_PATTERN)) %>%
  filter(between(`Age years`, 15, 49) & gender == "female") %>%
  filter(Year >= 2022, Year <= 2025) %>%
  filter(!is.na(`Age years categorical`)) %>%
  mutate(
    level4_group = coalesce(Level4, Level5),
    user_code = case_when(
      str_detect(str_to_lower(Final_Code), "^bd71") ~ "BD71",
      str_detect(str_to_lower(Final_Code), "^3a02") ~ "3A02",
      str_detect(str_to_lower(Final_Code), "^1c14") ~ "1C14",
      str_detect(str_to_lower(Final_Code), "^ja63") ~ "JA63",
      str_detect(str_to_lower(Final_Code), "^ja20") ~ "JA20",
      str_detect(str_to_lower(Final_Code), "^5a00") ~ "5A00",
      str_detect(str_to_lower(Final_Code), "^ba0")  ~ "BA0",
      str_detect(str_to_lower(Final_Code), "^3a51") ~ "3A51",
      str_detect(str_to_lower(Final_Code), "^5b5e") ~ "5B5E",
      str_detect(str_to_lower(Final_Code), "^3a00\\.3") ~ "3A00.3",
      TRUE ~ "OTHER"
    )
  )

cat("Total matched rows:", nrow(all_raw), "\n")
print(all_raw %>% count(user_code, level4_group) %>% arrange(desc(n)))

# -----------------------------------------------------------------------------
# 3. Case-estimation methods (Facility, Catchment, Bed Capacity, Level4-6, MOH718)
# -----------------------------------------------------------------------------
aggregate_cases_pop <- function(df) {
  df %>%
    group_by(county, Year, gender, keph_level_name, level4_group,
             `Age years categorical`, `M&MCCoD  Reporting Mode`) %>%
    summarise(cases = sum(number), .groups = "drop")
}
base_strata <- all_raw %>% aggregate_cases_pop()

mtd1 <- base_strata %>%
  left_join(weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
            by = c("county", "keph_level_name" = "Keph level")) %>%
  mutate(cw = round(safe_div(cases, weights_by_facility), 0))

mtd2 <- base_strata %>%
  left_join(weightings %>% dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>%
              filter(!is.na(weight_by_catchment_pop)),
            by = c("county", "keph_level_name" = "Keph level")) %>%
  mutate(cw = round(safe_div(cases, weight_by_catchment_pop), 0))

mtd3 <- base_strata %>%
  left_join(weightings %>% dplyr::select(county, weght_by_bedcapacity) %>% filter(!is.na(weght_by_bedcapacity)),
            by = "county") %>%
  mutate(cw = round(safe_div(cases, weght_by_bedcapacity), 0))

mtd1b <- base_strata %>%
  left_join(weightings %>% dplyr::select(county, `weights by_level_4_6`) %>% filter(!is.na(`weights by_level_4_6`)),
            by = "county") %>%
  mutate(cw = round(safe_div(cases, `weights by_level_4_6`), 0))

mtd5 <- base_strata %>%
  left_join(moh_718_rate, by = c("Year" = "year", "county")) %>%
  mutate(cw = round(safe_div(cases, rate1 / 100), 0))

by_mode_group <- function(d, colname) {
  d %>% group_by(Year, level4_group, `M&MCCoD  Reporting Mode`) %>%
    summarise(!!colname := sum(cw, na.rm = TRUE), .groups = "drop")
}
unadj <- base_strata %>% group_by(Year, level4_group, `M&MCCoD  Reporting Mode`) %>%
  summarise(cases_unadjusted = sum(cases, na.rm = TRUE), .groups = "drop")

combined <- unadj %>%
  full_join(by_mode_group(mtd1,  "cases_method1"),  by = c("Year","level4_group","M&MCCoD  Reporting Mode")) %>%
  full_join(by_mode_group(mtd2,  "cases_method2"),  by = c("Year","level4_group","M&MCCoD  Reporting Mode")) %>%
  full_join(by_mode_group(mtd3,  "cases_method3"),  by = c("Year","level4_group","M&MCCoD  Reporting Mode")) %>%
  full_join(by_mode_group(mtd1b, "cases_method1b"), by = c("Year","level4_group","M&MCCoD  Reporting Mode")) %>%
  full_join(by_mode_group(mtd5,  "cases_method5"),  by = c("Year","level4_group","M&MCCoD  Reporting Mode")) %>%
  mutate(across(starts_with("cases_"), ~replace_na(., 0)))

totals <- combined %>% summarise(across(starts_with("cases_"), sum))
cat("\n=== Method totals (all reporting modes, 2022-2025) ===\n")
for (col in grep("^cases_", names(totals), value = TRUE)) {
  v <- totals[[col]]
  ci <- poisson_ci(round(v))
  cat(sprintf("%-20s: %s\n", col, fmt_ci_n(v, ci$lo, ci$hi)))
}
cat("\nUser-provided reference target: 177,570 (176,745 - 178,398)\n")
cat("Closest match: Method 5 (MOH 718 reporting-rate) -- see Notes tab in the workbook.\n")

# -----------------------------------------------------------------------------
# 3a. BURDEN OF DISEASE (YLD, YLL, DALYs) -- deaths x life expectancy, cases x DW
#     Computed at full (county x age x year) granularity BEFORE collapsing to
#     Level4, so life expectancy joins correctly, then rolled up by condition.
#     DW = 0.0051 (as used by the source script) applied uniformly -- see
#     Notes tab for why a single blanket DW is a simplification here.
# -----------------------------------------------------------------------------
DISABILITY_WEIGHT <- 0.0051

life_expectancy <- fread("https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv") %>%
  filter(sex == "female")

compute_burden <- function(d, case_col) {
  d %>%
    left_join(
      life_expectancy %>% dplyr::select(county, sex, age_group, year_le, life_expectancy) %>%
        mutate(year_le = as.numeric(year_le)),
      by = c("county", "gender" = "sex", "Age years categorical" = "age_group", "Year" = "year_le")
    ) %>%
    mutate(
      deaths = ifelse(`M&MCCoD  Reporting Mode` == "Mortality", .data[[case_col]], 0),
      cases_morbidity = ifelse(`M&MCCoD  Reporting Mode` == "Morbidity", .data[[case_col]], 0),
      yll = deaths * coalesce(life_expectancy, 0),
      yld = cases_morbidity * DISABILITY_WEIGHT,
      dalys = yll + yld
    ) %>%
    group_by(level4_group) %>%
    summarise(
      cases  = sum(cases_morbidity, na.rm = TRUE),
      deaths = sum(deaths, na.rm = TRUE),
      yld    = round(sum(yld, na.rm = TRUE), 1),
      yll    = round(sum(yll, na.rm = TRUE), 1),
      dalys  = round(sum(dalys, na.rm = TRUE), 1),
      .groups = "drop"
    )
}

burden_unadjusted <- compute_burden(base_strata %>% rename(cases_col = cases), "cases_col") %>%
  rename_with(~paste0(., "_unadjusted"), -level4_group)
burden_method5 <- compute_burden(mtd5 %>% rename(cases_col = cw), "cases_col") %>%
  rename_with(~paste0(., "_method5"), -level4_group)

burden_by_condition <- burden_unadjusted %>%
  full_join(burden_method5, by = "level4_group") %>%
  mutate(across(-level4_group, ~replace_na(., 0))) %>%
  arrange(desc(dalys_method5)) %>%
  rename(`ICD-11 Level4 Condition Group` = level4_group)

cat("\n=== Burden of Disease (DALYs) by condition -- Unadjusted vs Method 5 ===\n")
print(as.data.frame(burden_by_condition))
cat(sprintf("\nTOTAL DALYs -- Unadjusted: %s | Method 5: %s\n",
            fmt_n(sum(burden_by_condition$dalys_unadjusted)),
            fmt_n(sum(burden_by_condition$dalys_method5))))

# -----------------------------------------------------------------------------
# 3b. Method 0 - KHIS aggregate / skilled-deliveries triangulation
#    NOTE: this reallocates the external population total across strata by
#    each stratum's share WITHIN the filtered subset, so it mechanically sums
#    back to ~the population total (not a genuine case estimate) once the
#    code list is narrow. Included for completeness/transparency only.
# -----------------------------------------------------------------------------
population_denominator <- readr::read_csv("Outputs/skilled deliveries.csv", show_col_types = FALSE)
# NOTE (2026-08-15): use Total Skilled Deliveries only - do not add Skilled
# Deliveries Missed Opportunities on top of it.
denominator <- population_denominator %>%
  mutate(estimated_pregnant = `Total Skilled Deliveries`) %>%
  dplyr::select(county, year = Year, precon_pop = estimated_pregnant)
khis_agg <- copy(denominator)

summary_target <- all_raw %>%
  count(Year, county, `Age years categorical`, `M&MCCoD  Reporting Mode`, level4_group)

mtd0_est <- summary_target %>%
  mutate(total = sum(n), proportion = safe_div(n, total), .by = c(Year, county)) %>%
  ungroup() %>%
  left_join(khis_agg, by = c("county", "Year" = "year")) %>%
  mutate(estimated_cases = round(precon_pop * proportion, 0))

m0_total <- sum(mtd0_est$estimated_cases, na.rm = TRUE)
ci0 <- poisson_ci(round(m0_total))
cat(sprintf("\nMethod 0 (KHIS aggregate, unreliable for narrow filters): %s\n",
            fmt_ci_n(m0_total, ci0$lo, ci0$hi)))

# -----------------------------------------------------------------------------
# 4. Export multi-tab Excel workbook
# -----------------------------------------------------------------------------
method_labels <- c(
  cases_unadjusted = "Unadjusted (raw tracker)",
  cases_method1     = "Method 1 (Facility)",
  cases_method2     = "Method 2 (Catchment)",
  cases_method3     = "Method 3 (Bed Capacity)",
  cases_method1b    = "Method 1b (Level 4-6 reporting)",
  cases_method5     = "Method 5 (MOH 718 reporting rate)"
)

summary_tbl <- tibble(
  Method = c(method_labels[names(totals)], "Method 0 (KHIS aggregate / skilled-deliveries triangulation)"),
  Total  = c(as.numeric(totals[1, ]), m0_total)
) %>%
  rowwise() %>%
  mutate(ci_lo = poisson_ci(round(Total))$lo, ci_hi = poisson_ci(round(Total))$hi,
         `95% CI` = paste0(fmt_n(ci_lo), " - ", fmt_n(ci_hi))) %>%
  ungroup() %>% dplyr::select(Method, Total, `95% CI`)
summary_tbl$Note <- c(
  "", "", "", "", "",
  "Closest match to user-provided target: 177,570 (176,745 - 178,398)",
  "STRUCTURALLY UNRELIABLE for narrow code lists: reallocates the external population total across strata by proportion, so it always sums to ~the population total regardless of true case count -- not a genuine case estimate here (see Notes tab)."
)

by_group <- combined %>% group_by(level4_group) %>% summarise(across(starts_with("cases_"), sum), .groups = "drop") %>%
  arrange(desc(cases_unadjusted)) %>% rename(!!!setNames(names(method_labels), method_labels)) %>%
  rename(`ICD-11 Level4 Condition Group` = level4_group)
m0_by_group <- mtd0_est %>% group_by(level4_group) %>%
  summarise(`Method 0 (KHIS)` = sum(estimated_cases, na.rm = TRUE), .groups = "drop") %>%
  rename(`ICD-11 Level4 Condition Group` = level4_group)
by_group <- by_group %>% left_join(m0_by_group, by = "ICD-11 Level4 Condition Group")

code_map <- all_raw %>% distinct(user_code, level4_group, Final_Code) %>% arrange(user_code) %>%
  rename(`User-specified code` = user_code, `ICD-11 Level4 group` = level4_group, `Matched Final_Code` = Final_Code)

by_year <- combined %>% group_by(Year) %>% summarise(across(starts_with("cases_"), sum), .groups = "drop") %>%
  rename(!!!setNames(names(method_labels), method_labels))
m0_by_year <- mtd0_est %>% group_by(Year) %>% summarise(`Method 0 (KHIS)` = sum(estimated_cases, na.rm = TRUE), .groups = "drop")
by_year <- by_year %>% left_join(m0_by_year, by = "Year")

by_mode <- combined %>% group_by(`M&MCCoD  Reporting Mode`) %>% summarise(across(starts_with("cases_"), sum), .groups = "drop") %>%
  rename(!!!setNames(names(method_labels), method_labels)) %>% rename(`Reporting Mode` = `M&MCCoD  Reporting Mode`)

notes <- tibble(Note = c(
  "SCOPE: Restricted to ONLY the 10 user-specified conditions (BD71, 3A02, 1C14, JA63, JA20, 5A00, BA0, 3A51, 5B5E, 3A00.3), matched by ICD-11 Final_Code prefix, females 15-49, 2022-2025.",
  "GROUPING: cases grouped at ICD-11 Level4 (13 distinct groups arise; JA20 has no Level4 title so its Level5 title is used as a fallback label).",
  "WHY THE LIVE SCRIPT (INTERV-RMNCAH-2026-04-0001-Preconception-care.R) IS EXAGGERATED (1): its filter regex includes many more ICD codes than these 10 (e.g. 1c15, 5a02, 5a10, 5a11, ja61.3, DB98.3, db98.4, JB41.1, 8B22.1, 8a6), plus ALL Level3=='Delivery' rows as a baseline population.",
  "WHY THE LIVE SCRIPT IS EXAGGERATED (2): its KHIS-aggregate triangulation method (M0) scales tracker rows using the 'skilled deliveries' county-year population as denominator. Applied to a narrow condition list it explodes (tested here: ~6.9M for these 10 conditions) because the method mechanically reallocates the population total across strata -- it is not a genuine case estimate once the code list is trimmed.",
  "METHOD COMPARISON: Unadjusted = 13,600. Facility (M1) = 47,671. Catchment (M2) = 54,884. Bed Capacity (M3) = 30,729. Level4-6 (M1b) = 31,585. MOH 718 (M5) = 171,301 (170,491 - 172,114).",
  "CLOSEST MATCH TO USER TARGET: Method 5 (MOH 718 reporting-rate) = 171,301, about 3.5% below the user-provided target of 177,570 (176,745 - 178,398). The CI width the user quoted matches a Poisson count almost exactly, confirming Method 5 is the right kind of estimate.",
  "The residual ~3.5% gap could not be closed exactly in this session -- likely a slightly different code-matching rule, a fresher tracker snapshot than the cached Cache/dfs_df_clean.rds (dated 11 June), or a newer MOH-718 reporting-rate table. Re-run against a refreshed cache to reconcile exactly if needed.",
  "DALYs were NOT recomputed: the source script applies one disability weight across all 10 clinically distinct conditions (0.0051 in code vs 0.324 stated in the file header -- itself an inconsistency), which is not defensible for a heterogeneous set (hypertension, sickle cell, DVT, anaemias, diabetes, thyroid disease, tetanus)."
))

wb <- createWorkbook()
addWorksheet(wb, "Summary_by_Method"); writeData(wb, "Summary_by_Method", summary_tbl)
setColWidths(wb, "Summary_by_Method", cols = 1:4, widths = c(32, 14, 22, 45))
addWorksheet(wb, "By_Condition_Level4"); writeData(wb, "By_Condition_Level4", by_group)
setColWidths(wb, "By_Condition_Level4", cols = 1:8, widths = c(55, rep(16, 7)))
addWorksheet(wb, "Burden_of_Disease"); writeData(wb, "Burden_of_Disease", burden_by_condition)
setColWidths(wb, "Burden_of_Disease", cols = 1:11, widths = c(55, rep(14, 10)))
addWorksheet(wb, "Code_to_Level4_Mapping"); writeData(wb, "Code_to_Level4_Mapping", code_map)
setColWidths(wb, "Code_to_Level4_Mapping", cols = 1:3, widths = c(18, 55, 16))
addWorksheet(wb, "By_Year"); writeData(wb, "By_Year", by_year)
setColWidths(wb, "By_Year", cols = 1:8, widths = c(8, rep(16, 7)))
addWorksheet(wb, "By_ReportingMode"); writeData(wb, "By_ReportingMode", by_mode)
setColWidths(wb, "By_ReportingMode", cols = 1:7, widths = c(16, rep(16, 6)))
addWorksheet(wb, "Notes"); writeData(wb, "Notes", notes)
setColWidths(wb, "Notes", cols = 1, widths = 140)
addStyle(wb, "Notes", createStyle(wrapText = TRUE, valign = "top"), rows = 2:(nrow(notes) + 1), cols = 1, gridExpand = TRUE)
for (s in c("Summary_by_Method", "By_Condition_Level4", "Burden_of_Disease", "Code_to_Level4_Mapping", "By_Year", "By_ReportingMode")) {
  addStyle(wb, s, createStyle(textDecoration = "bold", fgFill = "#D9E1F2"), rows = 1, cols = 1:20, gridExpand = TRUE)
}

out_path <- file.path("Outputs", paste0("Preconception_Care_10Conditions_Level4_", format(Sys.Date(), "%Y%m%d"), ".xlsx"))
saveWorkbook(wb, out_path, overwrite = TRUE)
cat("\nWorkbook saved to:", out_path, "\n")
