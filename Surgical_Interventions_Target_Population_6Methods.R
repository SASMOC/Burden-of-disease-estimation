# =============================================================================
# SURGICAL INTERVENTIONS - TARGET POPULATION ESTIMATION (6 METHODS)
# =============================================================================
# For each of the 534 SHA surgical interventions in the 'unique_interventions'
# sheet of exploded_surgeries_per_patient.xlsx, pulls the conditions listed in
# its ICD-11 column from the KHIS M&M tracker (df_dfs) and estimates the annual
# target population using the project's six methods:
#   Unadjusted, M1 (Facility), M2 (Catchment), M3 (Bed capacity),
#   M1b (Level 4-6), M5 (MOH 718 reporting rate)
# Same method code as INTERV-2026-01-06-0030_CHIARI1_MALFORNMATION.R.
#
# DEFINITIONS
#   Target population = Morbidity-mode records (cases) whose Final_Code starts
#     with any ICD-11 code listed for the intervention (prefix match, so
#     sub-codes are included; a record is counted once per intervention even
#     if it matches several listed codes).
#   Annual estimate   = total over 2022-2025 / 4 (year-to-year average).
#   Triangulated      = median of the five adjusted methods (M1, M2, M3, M1b, M5),
#     with min-max range across them.
#   Deaths            = Mortality-mode records, unadjusted, annual average.
# =============================================================================

rm(list = ls()); gc()
suppressMessages({
  library(tidyverse); library(readxl); library(data.table)
})
options(scipen = 999, dplyr.summarise.inform = FALSE)

source("master_cleaning.R")

YEARS     <- 2022:2025
N_YEARS   <- length(YEARS)
OUT_DIR   <- "Outputs"
STAMP     <- format(Sys.Date(), "%Y%m%d")
OUT_EST   <- file.path(OUT_DIR, paste0("Surgical_Interventions_6Method_Estimates_", STAMP, ".csv"))
OUT_CODE  <- file.path(OUT_DIR, paste0("Surgical_Interventions_Code_Contributions_", STAMP, ".csv"))
OUT_YEAR  <- file.path(OUT_DIR, paste0("Surgical_Interventions_Estimates_by_Year_", STAMP, ".csv"))

# -----------------------------------------------------------------------------
# 1. INTERVENTION -> ICD-11 MAPPING
# -----------------------------------------------------------------------------
map <- read_excel("exploded_surgeries_per_patient.xlsx", sheet = "unique_interventions",
                  range = cell_cols("A:F")) |>
  mutate(no = row_number()) |>
  rename(intervention = Intervention_name, icd = `ICD-11`)

code_list <- map |>
  filter(!is.na(icd), icd != "N/A") |>
  separate_rows(icd, sep = ";") |>
  mutate(icd = str_to_lower(str_trim(icd))) |>
  filter(icd != "") |>
  distinct(no, intervention, icd)

cat("[1] Interventions with codes:", n_distinct(code_list$no),
    "| distinct codes:", n_distinct(code_list$icd), "\n")

# -----------------------------------------------------------------------------
# 2. df_dfs (same construction as disease scripts) + pre-filter
# -----------------------------------------------------------------------------
fac <- facilities_df |>
  mutate(keph_level_name = case_when(code == 13939 ~ "Level 6", TRUE ~ keph_level_name))

df_dfs <- dfs_df |>
  mutate(
    number = 1,
    `Organisation unit code` = as.character(`Organisation unit code`),
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`)
  ) |>
  filter(Year %in% YEARS, !is.na(Final_Code)) |>
  left_join(fac, by = c("Organisation unit code" = "code")) |>
  mutate(`Age years categorical` = fix_age_groups(`Age years categorical`),
         county = fix_county_names(county))
rm(dfs_df); gc()

# Final_Codes matched by each listed code (prefix match)
uniq_codes <- unique(df_dfs$Final_Code)
code_hits <- map_dfr(unique(code_list$icd), function(cd)
  tibble(icd = cd, Final_Code = uniq_codes[startsWith(uniq_codes, cd)]))

df_sub <- df_dfs |> filter(Final_Code %in% code_hits$Final_Code)
rm(df_dfs); gc()
cat("[2] Records matching any listed code (2022-2025):", nrow(df_sub), "\n")

# -----------------------------------------------------------------------------
# 3. SIX METHODS (identical to the disease scripts)
# -----------------------------------------------------------------------------
aggregate_cases <- function(df) {
  df |>
    group_by(county, Year, gender, keph_level_name,
             `Age years categorical`, `M&MCCoD  Reporting Mode`) |>
    summarise(cases = sum(number), .groups = "drop")
}
w_fac  <- weightings |> dplyr::select(county, `Keph level`, weights_by_facility)
w_cat  <- weightings |> dplyr::select(county, `Keph level`, weight_by_catchment_pop) |>
  filter(!is.na(weight_by_catchment_pop))
w_bed  <- weightings |> dplyr::select(county, weght_by_bedcapacity) |> filter(!is.na(weght_by_bedcapacity))
w_l46  <- weightings |> dplyr::select(county, `weights by_level_4_6`) |> filter(!is.na(`weights by_level_4_6`))

six_methods <- function(raw) {
  a <- aggregate_cases(raw)
  m1 <- a |> left_join(w_fac, by = c("county", "keph_level_name" = "Keph level")) |>
    mutate(v = round(safe_div(cases, weights_by_facility), 0))
  m2 <- a |> left_join(w_cat, by = c("county", "keph_level_name" = "Keph level")) |>
    mutate(v = round(safe_div(cases, weight_by_catchment_pop), 0))
  m3 <- a |> left_join(w_bed, by = "county") |>
    mutate(v = round(safe_div(cases, weght_by_bedcapacity), 0))
  m1b <- a |> left_join(w_l46, by = "county") |>
    mutate(v = round(safe_div(cases, `weights by_level_4_6`), 0))
  m5 <- a |> left_join(moh_718_rate, by = c("Year" = "year", "county")) |>
    mutate(v = round(safe_div(cases, rate1 / 100), 0))
  bind_rows(
    a   |> mutate(method = "Unadjusted", v = cases),
    m1  |> mutate(method = "M1_Facility"),
    m2  |> mutate(method = "M2_Catchment"),
    m3  |> mutate(method = "M3_BedCapacity"),
    m1b |> mutate(method = "M1b_Level4_6"),
    m5  |> mutate(method = "M5_MOH718")
  ) |>
    group_by(Year, mode = `M&MCCoD  Reporting Mode`, method) |>
    summarise(v = sum(v, na.rm = TRUE), .groups = "drop")
}

# -----------------------------------------------------------------------------
# 4. RUN FOR EVERY INTERVENTION
# -----------------------------------------------------------------------------
ints <- distinct(code_list, no, intervention)
by_year <- vector("list", nrow(ints)); contrib <- vector("list", nrow(ints))
for (i in seq_len(nrow(ints))) {
  cds <- code_list$icd[code_list$no == ints$no[i]]
  fc  <- unique(code_hits$Final_Code[code_hits$icd %in% cds])
  raw <- df_sub |> filter(Final_Code %in% fc)
  if (nrow(raw) > 0) {
    by_year[[i]] <- six_methods(raw) |> mutate(no = ints$no[i])
    contrib[[i]] <- raw |>
      filter(`M&MCCoD  Reporting Mode` == "Morbidity") |>
      count(Final_Code, name = "records_2022_2025") |>
      mutate(no = ints$no[i])
  }
  if (i %% 50 == 0) cat("   ...", i, "of", nrow(ints), "\n")
}
by_year <- bind_rows(by_year); contrib <- bind_rows(contrib)

# Complete the grid so years with no records count as zero in the average
grid <- expand_grid(no = ints$no, Year = YEARS, mode = c("Morbidity", "Mortality"),
                    method = c("Unadjusted", "M1_Facility", "M2_Catchment",
                               "M3_BedCapacity", "M1b_Level4_6", "M5_MOH718"))
by_year <- grid |> left_join(by_year, by = c("no", "Year", "mode", "method")) |>
  mutate(v = replace_na(v, 0))

# -----------------------------------------------------------------------------
# 5. ANNUAL AVERAGES + TRIANGULATION
# -----------------------------------------------------------------------------
nat_pop <- pop_lookup |> filter(year_le %in% YEARS) |>
  group_by(year_le) |> summarise(pop = sum(pop, na.rm = TRUE))
avg_pop <- mean(nat_pop$pop)

cases <- by_year |> filter(mode == "Morbidity") |>
  group_by(no, method) |> summarise(avg = sum(v) / N_YEARS, .groups = "drop") |>
  pivot_wider(names_from = method, values_from = avg)
deaths <- by_year |> filter(mode == "Mortality", method == "Unadjusted") |>
  group_by(no) |> summarise(Deaths_Unadjusted = sum(v) / N_YEARS)

adj <- c("M1_Facility", "M2_Catchment", "M3_BedCapacity", "M1b_Level4_6", "M5_MOH718")
est <- ints |>
  left_join(cases, by = "no") |> left_join(deaths, by = "no") |>
  mutate(across(-c(no, intervention), ~ round(replace_na(.x, 0), 0))) |>
  rowwise() |>
  mutate(Triangulated_Median = round(median(c_across(all_of(adj)))),
         Range_Min = min(c_across(all_of(adj))),
         Range_Max = max(c_across(all_of(adj)))) |>
  ungroup() |>
  mutate(Rate_per_100k = round(Triangulated_Median / avg_pop * 1e5, 2),
         Codes_matched = map_chr(no, function(n) {
           x <- contrib |> filter(no == n) |> arrange(desc(records_2022_2025))
           if (nrow(x) == 0) "No tracker records" else
             paste0(x$Final_Code, " (", x$records_2022_2025, ")", collapse = "; ")
         }))

write_csv(est, OUT_EST)
write_csv(contrib |> left_join(ints, by = "no"), OUT_CODE)
write_csv(by_year |> left_join(ints, by = "no"), OUT_YEAR)
cat("[5] Average national population 2022-2025:", round(avg_pop), "\n")
cat("[5] Interventions with zero tracker cases:", sum(est$Unadjusted == 0), "\n")
cat("[5] Saved:", OUT_EST, "\n")
