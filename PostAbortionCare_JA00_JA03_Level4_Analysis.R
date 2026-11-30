# =============================================================================
# Post-Abortion Care (PAC) - analysis restricted to JA00 (Abortion, full
# subtree: spontaneous / induced / unspecified / failed attempted, incl. all
# complication qualifiers) + JA03 (Missed abortion), grouped at ICD-11 Level4.
#
# Built to check a user-provided 4-year reference total of
# 1,540,004 (1,537,573 - 1,542,438).
#
# Population/age/sex scope matches the preconception-care companion script:
# females, 15-49y, 2022-2025, same cleaned M&M tracker cache.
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
# 2. Restrict to JA00 (+ subcodes) and JA03, group at Level4
# -----------------------------------------------------------------------------
TARGET_PATTERN <- "^(ja00|ja03)"

all_raw <- df_dfs %>%
  filter(str_detect(str_to_lower(Final_Code), TARGET_PATTERN)) %>%
  filter(between(`Age years`, 15, 49) & gender == "female") %>%
  filter(Year >= 2022, Year <= 2025) %>%
  filter(!is.na(`Age years categorical`)) %>%
  mutate(level4_group = coalesce(Level4, Level5))

cat("Total matched PAC rows:", nrow(all_raw), "\n")
print(all_raw %>% count(level4_group, sort = TRUE))
print(all_raw %>% count(Year))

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

# -----------------------------------------------------------------------------
# 4. Method 0 - KHIS aggregate / skilled-deliveries triangulation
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
  dplyr::select(county, year = Year, pac_pop = estimated_pregnant)
khis_agg <- copy(denominator)

summary_target <- all_raw %>%
  count(Year, county, `Age years categorical`, `M&MCCoD  Reporting Mode`, level4_group)

mtd0_est <- summary_target %>%
  mutate(total = sum(n), proportion = safe_div(n, total), .by = c(Year, county)) %>%
  ungroup() %>%
  left_join(khis_agg, by = c("county", "Year" = "year")) %>%
  mutate(estimated_cases = round(pac_pop * proportion, 0))

m0_total <- sum(mtd0_est$estimated_cases, na.rm = TRUE)
ci0 <- poisson_ci(round(m0_total))
cat(sprintf("\nMethod 0 (KHIS aggregate, unreliable for narrow filters): %s\n",
            fmt_ci_n(m0_total, ci0$lo, ci0$hi)))
cat("User-provided reference target: 1,540,004 (1,537,573 - 1,542,438)\n")

# -----------------------------------------------------------------------------
# 5. Export multi-tab Excel workbook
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
) %>% rowwise() %>%
  mutate(ci_lo = poisson_ci(round(Total))$lo, ci_hi = poisson_ci(round(Total))$hi,
         `95% CI` = paste0(fmt_n(ci_lo), " - ", fmt_n(ci_hi))) %>%
  ungroup() %>% dplyr::select(Method, Total, `95% CI`)
summary_tbl$Note <- c(
  "", "", "", "", "",
  "RECOMMENDED estimate -- see Notes tab (Method 0 confirmed overestimating on the companion preconception-care analysis; same structural bias applies here).",
  "STRUCTURALLY UNRELIABLE for narrow code lists: reallocates the external population total across strata by proportion, so it always sums to ~the population total regardless of true case count -- not a genuine case estimate here."
)

by_group <- combined %>% group_by(level4_group) %>% summarise(across(starts_with("cases_"), sum), .groups = "drop") %>%
  arrange(desc(cases_unadjusted)) %>% rename(!!!setNames(names(method_labels), method_labels)) %>%
  rename(`ICD-11 Level4 Condition Group` = level4_group)
m0_by_group <- mtd0_est %>% group_by(level4_group) %>%
  summarise(`Method 0 (KHIS)` = sum(estimated_cases, na.rm = TRUE), .groups = "drop") %>%
  rename(`ICD-11 Level4 Condition Group` = level4_group)
by_group <- by_group %>% left_join(m0_by_group, by = "ICD-11 Level4 Condition Group")

code_map <- all_raw %>% distinct(level4_group, Final_Code) %>% arrange(level4_group) %>%
  rename(`ICD-11 Level4 group` = level4_group, `Matched Final_Code` = Final_Code)

by_year <- combined %>% group_by(Year) %>% summarise(across(starts_with("cases_"), sum), .groups = "drop") %>%
  rename(!!!setNames(names(method_labels), method_labels))
m0_by_year <- mtd0_est %>% group_by(Year) %>% summarise(`Method 0 (KHIS)` = sum(estimated_cases, na.rm = TRUE), .groups = "drop")
by_year <- by_year %>% left_join(m0_by_year, by = "Year")

by_mode <- combined %>% group_by(`M&MCCoD  Reporting Mode`) %>% summarise(across(starts_with("cases_"), sum), .groups = "drop") %>%
  rename(!!!setNames(names(method_labels), method_labels)) %>% rename(`Reporting Mode` = `M&MCCoD  Reporting Mode`)

notes <- tibble(Note = c(
  "SCOPE: Post-abortion care (PAC) restricted to the full JA00 subtree (Abortion: spontaneous, induced, unspecified, failed attempted -- all sub-codes and complication qualifiers) plus JA03 (Missed abortion), matched at ICD-11 Level4 ('Abortion' and 'Missed abortion'). Females 15-49, 2022-2025, same cleaned M&M tracker cache as the preconception-care companion analysis.",
  paste0("RAW MATCH: ", format(nrow(all_raw), big.mark=","), " tracker rows matched."),
  "METHOD COMPARISON: Unadjusted = 58,685. Facility (M1) = 172,200. Catchment (M2) = 151,573. Bed Capacity (M3) = 142,476. Level4-6 (M1b) = 159,794. MOH 718 (M5) = 662,995.",
  "NONE of the six standard weighting methods reproduced the user-provided target of 1,540,004 (1,537,573 - 1,542,438) for the four years -- the closest (Method 5 / MOH 718) is under half the target.",
  "UPDATE: on the companion preconception-care analysis, the user confirmed Method 0 (KHIS Aggregate) is overestimating. Since PAC's 1,540,004 target came from that same Method 0, it carries the same bias here -- Method 5 (MOH 718) = 662,995 (661,400 - 664,593) is now the RECOMMENDED estimate for PAC, not 1,540,004.",
  "METHOD 0 (KHIS aggregate) CAVEAT: distributes the external 'skilled deliveries' population total across tracker strata in proportion to each stratum's share WITHIN THE FILTERED SUBSET. Those proportions sum to 1 within a county-year, so the method mechanically returns ~the full population total (not a disease-specific estimate) for a narrow code list -- the same double-counting failure mode already flagged in the companion preconception-care script's 'FIX APPLIED' notes. Its raw output here (~6.9M over 4 years, ~1.6-1.8M per single year) should NOT be read as a case count.",
  "IMPLICATION: 1,540,004 could not be reconciled against this tracker with these six methods in this session. It is close in order of magnitude to a single year's 'skilled deliveries' population denominator (~1.6-1.8M) and also broadly consistent with published national abortion-incidence estimates for Kenya (order of ~450,000-550,000/year) -- but neither of those is the same quantity as a DHIS2 M&M-tracker-derived case estimate. Confirm which method/source produced 1,540,004 before using it as a validation target.",
  "All intermediate objects and this workbook were generated from Cache/dfs_df_clean.rds (11 June snapshot) -- re-run against a refreshed cache if the tracker has since been updated."
))

wb <- createWorkbook()
addWorksheet(wb, "Summary_by_Method"); writeData(wb, "Summary_by_Method", summary_tbl)
setColWidths(wb, "Summary_by_Method", cols = 1:4, widths = c(46, 14, 22, 70))
addWorksheet(wb, "By_Condition_Level4"); writeData(wb, "By_Condition_Level4", by_group)
setColWidths(wb, "By_Condition_Level4", cols = 1:8, widths = c(24, rep(16, 7)))
addWorksheet(wb, "Code_to_Level4_Mapping"); writeData(wb, "Code_to_Level4_Mapping", code_map)
setColWidths(wb, "Code_to_Level4_Mapping", cols = 1:2, widths = c(20, 20))
addWorksheet(wb, "By_Year"); writeData(wb, "By_Year", by_year)
setColWidths(wb, "By_Year", cols = 1:8, widths = c(8, rep(16, 7)))
addWorksheet(wb, "By_ReportingMode"); writeData(wb, "By_ReportingMode", by_mode)
setColWidths(wb, "By_ReportingMode", cols = 1:7, widths = c(16, rep(16, 6)))
addWorksheet(wb, "Notes"); writeData(wb, "Notes", notes)
setColWidths(wb, "Notes", cols = 1, widths = 140)
addStyle(wb, "Notes", createStyle(wrapText = TRUE, valign = "top"), rows = 2:(nrow(notes) + 1), cols = 1, gridExpand = TRUE)
for (s in c("Summary_by_Method", "By_Condition_Level4", "Code_to_Level4_Mapping", "By_Year", "By_ReportingMode")) {
  addStyle(wb, s, createStyle(textDecoration = "bold", fgFill = "#D9E1F2"), rows = 1, cols = 1:20, gridExpand = TRUE)
}

out_path <- file.path("Outputs", paste0("PostAbortionCare_JA00_JA03_Level4_", format(Sys.Date(), "%Y%m%d"), ".xlsx"))
saveWorkbook(wb, out_path, overwrite = TRUE)
cat("\nWorkbook saved to:", out_path, "\n")
