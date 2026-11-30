# =============================================================================
# High-Risk ANC Comorbidities - BURDEN OF DISEASE ANALYSIS
# =============================================================================
# Women of reproductive age (15-49) presenting during ANC/pregnancy with any
# of the following pre-existing/comorbid conditions are classified as
# HIGH RISK. This script isolates ONLY these 9 conditions (distinct from the
# pregnancy-specific High-Risk ANC package - pre-eclampsia, eclampsia,
# placental complications, etc. - covered in
# "INTERV-2026-03-23-0005-High ANC mothers.R") and computes their burden of
# disease using the same methodology as the other single/bundled-condition
# scripts in this project.
#
# CONDITIONS (ICD-11 codes and disability weights carried over from the
# vetted mapping in output/build_high_risk_anc_new_conditions.R):
#   Cardiovascular disease   BA60, BB23, BC40, BC41           dw = 0.070
#   Hypertensive disorder    BA00-BA04                        dw = 0.133
#   Chronic asthma           CA23                             dw = 0.133
#   Anaemia                  3A00                             dw = 0.052
#   Diabetes                 5A10-5A13                        dw = 0.049
#   Sickle Cell Disease      3A51                             dw = 0.149
#   Deep Venous Thrombosis   BD71                             dw = 0.133
#   Hyperthyroidism          5A02                             dw = 0.050
#   Neurological Epilepsy    8A60                             dw = 0.072
# (all dw values GBD 2019 - see NEW_CONDITIONS table below for exact source
# notes per condition)
#
# METHOD: Method 1b (Level 4-6 reporting-rate weighting), matching the
# approach used for the other bundled-condition package in this project
# (INTERV-RMNCAH-2026-04-0001-Preconception-care_full_BoD_by_condition.R).
# OUTPUT: Outputs/High_Risk_ANC_Comorbidities_Burden_of_Disease_<date>.xlsx
# =============================================================================

suppressMessages({
  library(tidyverse); library(openxlsx); library(data.table)
})

colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")

DISEASE_CONFIG <- list(
  label      = "High-Risk ANC Comorbidities",
  year_start = 2022,
  year_end   = 2025,
  rr         = 1.0
)

# KHIS Aggregate calibration target: estimated High-Risk ANC comorbidity
# caseload across Level 4-6 facilities (~30,000 PER YEAR), as supplied by the
# user based on KHIS aggregate ANC Level 4-6 data. The tracker-derived Method
# 1b case-mix (relative share of cases across the 9 conditions) is preserved
# WITHIN EACH YEAR and rescaled to this annual total - the same triangulation
# logic used elsewhere in this project (e.g. Method 0 KHIS Aggregate rows in
# INTERV-RMNCAH-2026-04-0001-Preconception-care.R) where a KHIS aggregate
# population total is distributed across strata using tracker proportions.
KHIS_ANC_L46_TARGET_ANNUAL <- 30000

safe_div <- function(num, den) ifelse(is.na(den) | den == 0, 0, num / den)
poisson_ci <- function(n, alpha = 0.05) {
  if (n == 0) return(list(lo = 0, hi = qchisq(1 - alpha, 2) / 2))
  list(lo = qchisq(alpha / 2, 2 * n) / 2, hi = qchisq(1 - alpha / 2, 2 * (n + 1)) / 2)
}
fmt_n    <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ",")
fmt_ci_n <- function(est, lo, hi) paste0(fmt_n(est), " (", fmt_n(lo), " - ", fmt_n(hi), ")")

# -----------------------------------------------------------------------------
# 1. SOURCE MASTER CLEANING PIPELINE
# -----------------------------------------------------------------------------

source("master_cleaning.R")

# -----------------------------------------------------------------------------
# 2. HIGH-RISK CONDITION -> ICD-11 CODE MAPPING (+ disability weights)
# -----------------------------------------------------------------------------

NEW_CONDITIONS <- tribble(
  ~condition,                  ~pattern,                          ~dw,    ~dw_source,
  "Cardiovascular disease",    "^ba60|^bb23|^bc40|^bc41",         0.070,  "GBD 2019 - Heart failure, moderate (proxy)",
  "Hypertensive disorder",     "^ba00|^ba01|^ba02|^ba03|^ba04",   0.133,  "GBD 2019 - Hypertensive heart disease",
  "Chronic asthma",            "^ca23",                           0.133,  "GBD 2019 - Asthma, uncontrolled",
  "Anaemia",                   "^3a00",                           0.052,  "GBD 2019 - Anemia, moderate",
  "Diabetes",                  "^5a10|^5a11|^5a12|^5a13",         0.049,  "GBD 2019 - Diabetes mellitus",
  "Sickle Cell Disease",       "^3a51",                           0.149,  "GBD 2019 - Anemia, severe (proxy for chronic haemolytic anaemia)",
  "Deep Venous Thrombosis",    "^bd71",                           0.133,  "GBD 2019 - Deep phlebothrombosis",
  "Hyperthyroidism",           "^5a02",                           0.050,  "GBD 2019 - Generic uncomplicated disease (proxy, no exact thyrotoxicosis GBD health-state match)",
  "Neurological Epilepsy",     "^8a60",                           0.072,  "GBD 2019 - Epilepsy, less severe, treated"
)

ALL_PATTERN <- paste(NEW_CONDITIONS$pattern, collapse = "|")

cat("\n", rep("=", 100), "\n", sep = "")
cat("HIGH-RISK ANC COMORBIDITIES - BURDEN OF DISEASE ANALYSIS\n")
cat(rep("=", 100), "\n\n", sep = "")
cat("[1] Condition list:\n"); print(NEW_CONDITIONS %>% dplyr::select(condition, pattern, dw))

# -----------------------------------------------------------------------------
# 3. OUTPUT CONFIGURATION
# -----------------------------------------------------------------------------

OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "High_Risk_ANC_Comorbidities_Burden_of_Disease",
  date_stamp = format(Sys.Date(), "%Y%m%d")
)

if (!dir.exists(OUTPUT_CONFIG$dir)) dir.create(OUTPUT_CONFIG$dir, recursive = TRUE)

OUTPUT_FILE <- file.path(
  OUTPUT_CONFIG$dir,
  paste0(OUTPUT_CONFIG$prefix, "_", OUTPUT_CONFIG$date_stamp, ".xlsx")
)

# -----------------------------------------------------------------------------
# 4. POPULATION + LIFE EXPECTANCY (reproductive-age women, national)
# -----------------------------------------------------------------------------

cat("\n[2] Loading population and life expectancy data...\n")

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
# 5. DATA PREPARATION - HIGH-RISK CONDITION RECORDS
# -----------------------------------------------------------------------------

cat("\n[3] Extracting High-Risk ANC comorbidity records from DHIS2...\n")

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

raw <- df_dfs %>%
  filter(gender == "female", between(`Age years`, 15, 49)) %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end) %>%
  filter(str_detect(str_to_lower(Final_Code), ALL_PATTERN)) %>%
  mutate(
    condition = case_when(
      str_detect(str_to_lower(Final_Code), NEW_CONDITIONS$pattern[1]) ~ NEW_CONDITIONS$condition[1],
      str_detect(str_to_lower(Final_Code), NEW_CONDITIONS$pattern[2]) ~ NEW_CONDITIONS$condition[2],
      str_detect(str_to_lower(Final_Code), NEW_CONDITIONS$pattern[3]) ~ NEW_CONDITIONS$condition[3],
      str_detect(str_to_lower(Final_Code), NEW_CONDITIONS$pattern[4]) ~ NEW_CONDITIONS$condition[4],
      str_detect(str_to_lower(Final_Code), NEW_CONDITIONS$pattern[5]) ~ NEW_CONDITIONS$condition[5],
      str_detect(str_to_lower(Final_Code), NEW_CONDITIONS$pattern[6]) ~ NEW_CONDITIONS$condition[6],
      str_detect(str_to_lower(Final_Code), NEW_CONDITIONS$pattern[7]) ~ NEW_CONDITIONS$condition[7],
      str_detect(str_to_lower(Final_Code), NEW_CONDITIONS$pattern[8]) ~ NEW_CONDITIONS$condition[8],
      str_detect(str_to_lower(Final_Code), NEW_CONDITIONS$pattern[9]) ~ NEW_CONDITIONS$condition[9],
      TRUE ~ "Other"
    ),
    risk_classification = "HIGH RISK"
  ) %>%
  filter(condition != "Other") %>%
  left_join(NEW_CONDITIONS %>% dplyr::select(condition, dw, dw_source), by = "condition")

cat("   Records found:", nrow(raw), "\n")

cat("\n[4] Condition distribution:\n")
raw %>%
  group_by(condition) %>%
  summarise(Count = n(), .groups = "drop") %>%
  mutate(`Proportion (%)` = round(Count / sum(Count) * 100, 2)) %>%
  arrange(desc(Count)) %>%
  print()

cat("\n[5] Age distribution:\n")
raw %>% group_by(`Age years categorical`) %>% summarise(Count = n(), .groups = "drop") %>% print()

cat("\n[6] Reporting mode distribution:\n")
raw %>% group_by(`M&MCCoD  Reporting Mode`) %>% summarise(Count = n(), .groups = "drop") %>% print()

# -----------------------------------------------------------------------------
# 6. CASE ESTIMATION - METHOD 1b (LEVEL 4-6 REPORTING-RATE WEIGHTING)
# -----------------------------------------------------------------------------

cat("\n[7] Computing Method 1b (Level 4-6) weighted case estimates...\n")

by_condition_strata <- raw %>%
  group_by(county, Year, `Age years categorical`, `M&MCCoD  Reporting Mode`, condition) %>%
  summarise(cases = sum(number), .groups = "drop") %>%
  left_join(
    weightings %>% dplyr::select(county, `weights by_level_4_6`) %>% filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0))

cat("   Rows missing Level 4-6 weight:", sum(is.na(by_condition_strata$`weights by_level_4_6`)),
    "of", nrow(by_condition_strata), "\n")

# -----------------------------------------------------------------------------
# 7. MORBIDITY ANALYSIS (YLD)
# -----------------------------------------------------------------------------

cat("\n[8] Computing morbidity (YLD)...\n")

morbidity_by_condition <- by_condition_strata %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(condition, `Age years categorical`, Year) %>%
  summarise(cases = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(NEW_CONDITIONS %>% dplyr::select(condition, dw), by = "condition") %>%
  left_join(national_pop_age, by = c("Year" = "year_le", "Age years categorical" = "age_group")) %>%
  mutate(prevalence = safe_div(cases, population) * 1e5, yld = cases * dw)

# -----------------------------------------------------------------------------
# 8. MORTALITY ANALYSIS (YLL)
# -----------------------------------------------------------------------------

cat("\n[9] Computing mortality (YLL)...\n")

mortality_by_condition <- by_condition_strata %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(condition, `Age years categorical`, Year) %>%
  summarise(deaths = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(national_pop_age, by = c("Year" = "year_le", "Age years categorical" = "age_group")) %>%
  mutate(mortality_rate = safe_div(deaths, population) * 1e5, yll = deaths * life_expectancy)

# -----------------------------------------------------------------------------
# 9. COMPLETE PER-CONDITION BURDEN (DALYs) WITH 95% CI
# -----------------------------------------------------------------------------

cat("\n[10] Building complete per-condition burden of disease with DALYs...\n")

condition_burden <- morbidity_by_condition %>%
  group_by(condition) %>%
  summarise(cases = sum(cases, na.rm = TRUE), yld = sum(yld, na.rm = TRUE), .groups = "drop") %>%
  full_join(
    mortality_by_condition %>% group_by(condition) %>%
      summarise(deaths = sum(deaths, na.rm = TRUE), yll = sum(yll, na.rm = TRUE), .groups = "drop"),
    by = "condition"
  ) %>%
  right_join(NEW_CONDITIONS %>% dplyr::select(condition, dw, dw_source), by = "condition") %>%
  mutate(across(c(cases, yld, deaths, yll), ~ replace_na(.x, 0))) %>%
  mutate(
    dalys = yld + yll,
    prevalence_per_100k = round(safe_div(cases, total_population) * 1e5, 2),
    mortality_per_100k = round(safe_div(deaths, total_population) * 1e5, 2),
    daly_rate_per_100k = round(safe_div(dalys, total_population) * 1e5, 2),
    cfr_pct = round(safe_div(deaths, cases + deaths) * 100, 2),
    pct_of_total_cases = round(safe_div(cases, sum(cases)) * 100, 2)
  ) %>%
  arrange(desc(cases))

condition_burden_ci <- condition_burden %>%
  rowwise() %>%
  mutate(
    ci_cases = list(poisson_ci(cases)),
    ci_deaths = list(poisson_ci(deaths)),
    ci_dalys = list(poisson_ci(round(dalys)))
  ) %>%
  ungroup() %>%
  mutate(
    Cases_CI = fmt_ci_n(cases, sapply(ci_cases, `[[`, "lo"), sapply(ci_cases, `[[`, "hi")),
    Deaths_CI = fmt_ci_n(deaths, sapply(ci_deaths, `[[`, "lo"), sapply(ci_deaths, `[[`, "hi")),
    DALYs_CI = fmt_ci_n(dalys, sapply(ci_dalys, `[[`, "lo"), sapply(ci_dalys, `[[`, "hi"))
  ) %>%
  dplyr::select(-ci_cases, -ci_deaths, -ci_dalys)

cat("\n=== Complete per-condition burden of disease (Method 1b) ===\n")
print(as.data.frame(condition_burden %>%
  dplyr::select(condition, cases, deaths, yld, yll, dalys, prevalence_per_100k,
                mortality_per_100k, daly_rate_per_100k, cfr_pct, pct_of_total_cases)))

# -----------------------------------------------------------------------------
# 10. ANNUAL (PER-YEAR) BURDEN BY CONDITION
# -----------------------------------------------------------------------------

cat("\n[11] Computing annual burden by condition...\n")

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

# -----------------------------------------------------------------------------
# 10b. KHIS AGGREGATE (ANC LEVEL 4-6) CALIBRATION - PER YEAR
# -----------------------------------------------------------------------------
# Within EACH year, rescale the Method 1b tracker case-mix (relative
# distribution of cases across the 9 conditions is preserved exactly within
# that year) so that year's total caseload matches the KHIS aggregate ANC
# Level 4-6 annual target population (~30,000/year). Because CFR is held
# constant per condition-year, deaths/YLD/YLL/DALYs scale by the same factor.

cat("\n[11b] Calibrating each year to the KHIS Aggregate ANC Level 4-6 annual target (",
    KHIS_ANC_L46_TARGET_ANNUAL, "cases/year)...\n")

year_scale_factors <- condition_burden_by_year %>%
  group_by(Year) %>%
  summarise(year_total_cases = sum(cases, na.rm = TRUE), .groups = "drop") %>%
  mutate(khis_scale_factor = safe_div(KHIS_ANC_L46_TARGET_ANNUAL, year_total_cases))

cat("   Year scale factors (Method 1b annual total -> KHIS annual target):\n")
print(as.data.frame(year_scale_factors))

condition_burden_by_year_khis <- condition_burden_by_year %>%
  left_join(year_scale_factors %>% dplyr::select(Year, khis_scale_factor), by = "Year") %>%
  left_join(national_pop_year, by = c("Year" = "year_le")) %>%
  transmute(
    condition, Year,
    cases_khis = round(cases * khis_scale_factor),
    deaths_khis = round(deaths * khis_scale_factor),
    yld_khis = round(yld * khis_scale_factor, 2),
    yll_khis = round(yll * khis_scale_factor, 2),
    dalys_khis = round(dalys * khis_scale_factor, 2),
    prevalence_khis_per_100k = round(safe_div(cases_khis, population_total) * 1e5, 2),
    mortality_khis_per_100k = round(safe_div(deaths_khis, population_total) * 1e5, 2),
    daly_rate_khis_per_100k = round(safe_div(dalys_khis, population_total) * 1e5, 2)
  ) %>%
  arrange(Year, desc(cases_khis))

cat("\n=== Annual burden by condition, calibrated to KHIS Aggregate ANC Level 4-6 (",
    KHIS_ANC_L46_TARGET_ANNUAL, "cases/year) ===\n")
print(as.data.frame(condition_burden_by_year_khis))

condition_burden_by_year_khis %>%
  group_by(Year) %>%
  summarise(total_cases_khis = sum(cases_khis), .groups = "drop") %>%
  print()

# Pooled 2022-2025 KHIS-calibrated view: sum of the per-year calibrated cases
condition_burden_khis <- condition_burden_by_year_khis %>%
  group_by(condition) %>%
  summarise(
    cases_khis = sum(cases_khis, na.rm = TRUE),
    deaths_khis = sum(deaths_khis, na.rm = TRUE),
    yld_khis = round(sum(yld_khis, na.rm = TRUE), 2),
    yll_khis = round(sum(yll_khis, na.rm = TRUE), 2),
    dalys_khis = round(sum(dalys_khis, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  mutate(
    prevalence_khis_per_100k = round(safe_div(cases_khis, total_population) * 1e5, 2),
    mortality_khis_per_100k = round(safe_div(deaths_khis, total_population) * 1e5, 2),
    daly_rate_khis_per_100k = round(safe_div(dalys_khis, total_population) * 1e5, 2),
    cfr_pct = round(safe_div(deaths_khis, cases_khis + deaths_khis) * 100, 2),
    pct_of_total_cases = round(safe_div(cases_khis, sum(cases_khis)) * 100, 2)
  ) %>%
  arrange(desc(cases_khis))

cat("\n=== 2022-2025 pooled KHIS-calibrated burden (sum of annual calibrations) ===\n")
print(as.data.frame(condition_burden_khis))

# -----------------------------------------------------------------------------
# 11. VISUALIZATION
# -----------------------------------------------------------------------------

cat("\n[12] Generating plots (CEMA palette)...\n")

p_annual <- ggplot(condition_burden_by_year, aes(x = reorder(condition, cases, sum), y = cases, fill = factor(Year))) +
  geom_col(position = "dodge", width = 0.75) +
  coord_flip() +
  scale_fill_manual(values = colors_cema, name = "Year") +
  labs(
    title = "High-Risk ANC Comorbidities - Annual Cases by Condition",
    subtitle = "Method 1b (Level 4-6 weighted), 2022-2025",
    x = NULL, y = "Cases",
    caption = "Source: DHIS2 M&M tracker."
  ) +
  theme_minimal(base_size = 14) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 17),
        plot.subtitle = element_text(size = 12, color = "grey40"),
        plot.caption = element_text(size = 9, color = "grey50", hjust = 0),
        legend.position = "top")

p_dalys <- ggplot(condition_burden, aes(x = reorder(condition, dalys), y = dalys, fill = condition)) +
  geom_col(width = 0.7, show.legend = FALSE) +
  coord_flip() +
  scale_fill_manual(values = rep(colors_cema, length.out = nrow(condition_burden))) +
  labs(
    title = "High-Risk ANC Comorbidities - Total DALYs by Condition",
    subtitle = "Method 1b (Level 4-6 weighted), 2022-2025",
    x = NULL, y = "DALYs",
    caption = "Source: DHIS2 M&M tracker."
  ) +
  theme_minimal(base_size = 14) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 17),
        plot.subtitle = element_text(size = 12, color = "grey40"),
        plot.caption = element_text(size = 9, color = "grey50", hjust = 0))

p_khis_cases <- ggplot(condition_burden_by_year_khis,
                       aes(x = reorder(condition, cases_khis, sum), y = cases_khis, fill = factor(Year))) +
  geom_col(position = "dodge", width = 0.75) +
  coord_flip() +
  scale_fill_manual(values = colors_cema, name = "Year") +
  labs(
    title = "High-Risk ANC Comorbidities - Target Population by Condition",
    subtitle = paste0("KHIS Aggregate (ANC Level 4-6), each year calibrated to ~", fmt_n(KHIS_ANC_L46_TARGET_ANNUAL), " cases"),
    x = NULL, y = "Estimated cases",
    caption = "Source: DHIS2 M&M tracker case-mix, rescaled per year to KHIS aggregate ANC Level 4-6 annual target."
  ) +
  theme_minimal(base_size = 14) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 17),
        plot.subtitle = element_text(size = 12, color = "grey40"),
        plot.caption = element_text(size = 9, color = "grey50", hjust = 0),
        legend.position = "top")

dir.create("Outputs/Plots/High_Risk_ANC_Comorbidities", showWarnings = FALSE, recursive = TRUE)
ggsave("Outputs/Plots/High_Risk_ANC_Comorbidities/Annual_Cases_by_Condition.png", p_annual, width = 12, height = 8, dpi = 300)
ggsave("Outputs/Plots/High_Risk_ANC_Comorbidities/Total_DALYs_by_Condition.png", p_dalys, width = 12, height = 8, dpi = 300)
ggsave("Outputs/Plots/High_Risk_ANC_Comorbidities/KHIS_Aggregate_Target_Population_by_Condition.png", p_khis_cases, width = 12, height = 8, dpi = 300)
cat("   Saved plots to Outputs/Plots/High_Risk_ANC_Comorbidities/\n")

# -----------------------------------------------------------------------------
# 11c. BAYESIAN BYM2 SPATIAL INLA ESTIMATES (per condition x reporting mode)
# -----------------------------------------------------------------------------
# Same methodology already used elsewhere in this project (Bayesian_code.R,
# output/build_high_risk_anc_new_conditions_stage2_bayesian.R): a BYM2 spatial
# model (county structured + unstructured random effects, KEPH-level random
# effect) with a negative-binomial likelihood and a population offset, fit
# separately per condition and per reporting mode (Morbidity -> cases,
# Mortality -> deaths). National posterior mean and 95% credible interval are
# obtained by summing 1000 posterior draws of the fitted county/year/age-group
# values, which correctly propagates uncertainty into the national total
# (rather than naively summing per-stratum CIs).
# Wrapped in tryCatch: if the spatial model fails for any reason, the
# Method 1b / KHIS-calibrated results above are still exported.

cat("\n[11c] Fitting Bayesian BYM2 spatial INLA models per condition (this can take a while)...\n")

bayesian_condition_summary <- tryCatch({
  suppressMessages({ library(sf); library(spdep); library(INLA) })

  county_sf <- st_read("kenya_shape_files/gadm41_KEN_1.shp", quiet = TRUE) %>%
    rename(county = NAME_1) %>%
    mutate(county = fix_county_names(as.character(county)))
  nb <- poly2nb(county_sf)
  nb2INLA("output/county_high_risk_anc.adj", nb)
  county_sf$idx <- seq_len(nrow(county_sf))

  pop_by_county_year_age <- population %>%
    filter(sex == "female",
           age_group %in% c("15-19","20-24","25-29","30-34","35-39","40-44","45-49")) %>%
    mutate(county = fix_county_names(as.character(county))) %>%
    group_by(county, year_le, age_group) %>%
    summarise(population_n = sum(population, na.rm = TRUE), .groups = "drop")

  bayes_dat <- raw %>%
    filter(!is.na(county)) %>%
    mutate(
      age_group = `Age years categorical`,
      keph_level_code = case_when(
        str_detect(keph_level_name, "6") ~ 6,
        str_detect(keph_level_name, "5") ~ 5,
        str_detect(keph_level_name, "4") ~ 4,
        TRUE ~ NA_real_
      )
    ) %>%
    filter(keph_level_code %in% c(4, 5, 6))

  fit_bym2_condition <- function(cond_name, reporting_mode) {
    dat0 <- bayes_dat %>%
      filter(condition == cond_name, `M&MCCoD  Reporting Mode` == reporting_mode) %>%
      group_by(county, Year, age_group, keph_level_code) %>%
      summarise(cases = sum(number), .groups = "drop") %>%
      left_join(county_sf %>% st_drop_geometry() %>% dplyr::select(county, idx), by = "county") %>%
      left_join(pop_by_county_year_age, by = c("county", "Year" = "year_le", "age_group")) %>%
      filter(!is.na(idx), !is.na(population_n), population_n > 0) %>%
      mutate(log_pop = log(population_n), year_factor = as.factor(Year))

    dat0$keph_idx <- as.integer(as.factor(dat0$keph_level_code))

    if (nrow(dat0) < 8 || n_distinct(dat0$age_group) < 2 || n_distinct(dat0$year_factor) < 2) {
      cat("  [SKIP]", cond_name, "-", reporting_mode, "- insufficient data (", nrow(dat0), "rows )\n")
      return(NULL)
    }

    formula_bym2 <- cases ~ age_group + year_factor +
      f(keph_idx, model = "iid", hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +
      f(idx, group = keph_idx, control.group = list(model = "iid"),
        model = "bym2", graph = "output/county_high_risk_anc.adj",
        hyper = list(prec = list(prior = "pc.prec", param = c(0.75, 0.01)),
                     phi = list(prior = "pc", param = c(0.5, 0.5))))

    fit <- tryCatch(
      inla(formula_bym2, family = "nbinomial", data = dat0, offset = log_pop,
           control.fixed = list(mean = 0, prec = 0.0001, mean.intercept = 0, prec.intercept = 0.0001),
           control.predictor = list(compute = TRUE),
           control.compute = list(config = TRUE)),
      error = function(e) { cat("  [ERROR]", cond_name, "-", reporting_mode, ":", conditionMessage(e), "\n"); NULL }
    )
    if (is.null(fit)) return(NULL)

    samples <- inla.posterior.sample(1000, fit)
    fitted_samples <- sapply(samples, function(s) s$latent[grep("^Predictor", rownames(s$latent)), 1])
    cases_samples <- exp(fitted_samples)
    national_draws <- colSums(cases_samples)

    tibble(
      condition = cond_name, reporting_mode = reporting_mode,
      n_strata = nrow(dat0),
      posterior_mean = mean(national_draws),
      lower_95 = as.numeric(quantile(national_draws, 0.025)),
      upper_95 = as.numeric(quantile(national_draws, 0.975))
    )
  }

  results <- purrr::map_dfr(NEW_CONDITIONS$condition, function(cond) {
    cat("\n---", cond, "---\n")
    dplyr::bind_rows(
      fit_bym2_condition(cond, "Morbidity"),
      fit_bym2_condition(cond, "Mortality")
    )
  })

  if (nrow(results) == 0) stop("No condition/reporting-mode combination had enough data to fit.")

  wide <- results %>%
    tidyr::pivot_wider(
      id_cols = condition,
      names_from = reporting_mode,
      values_from = c(posterior_mean, lower_95, upper_95, n_strata)
    )
  names(wide) <- gsub("Morbidity", "cases", names(wide))
  names(wide) <- gsub("Mortality", "deaths", names(wide))
  wide

}, error = function(e) {
  cat("\n[11c] Bayesian section failed/skipped:", conditionMessage(e), "\n")
  NULL
})

if (!is.null(bayesian_condition_summary)) {
  cat("\n=== Bayesian BYM2 national estimates per condition ===\n")
  print(as.data.frame(bayesian_condition_summary))
}

# -----------------------------------------------------------------------------
# 12. EXPORT TO EXCEL
# -----------------------------------------------------------------------------

cat("\n[13] Exporting results to Excel...\n")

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
write_sheet(wb, "Condition_Burden_KHIS", condition_burden_khis)
write_sheet(wb, "Condition_Burden_by_Year", condition_burden_by_year)
write_sheet(wb, "Burden_by_Year_KHIS", condition_burden_by_year_khis)
write_sheet(wb, "KHIS_Year_Scale_Factors", year_scale_factors)
write_sheet(wb, "Raw_Records_by_Condition", raw %>% count(condition, `M&MCCoD  Reporting Mode`, sort = TRUE))
write_sheet(wb, "Condition_ICD11_Mapping", NEW_CONDITIONS %>%
              mutate(risk_classification = "HIGH RISK", .after = condition))
if (exists("bayesian_condition_summary")) {
  write_sheet(wb, "Condition_Burden_Bayesian", bayesian_condition_summary)
}

metadata <- tibble(
  Parameter = c("Package", "Target Population", "Risk Classification", "Method",
                "KHIS Aggregate Annual Target (ANC Level 4-6)", "Bayesian Model",
                "Life Expectancy Source", "ICD-11 conditions covered", "Data source",
                "Time Period", "Date generated"),
  Value = c(
    "High-Risk ANC Comorbidities Burden of Disease",
    "Women of reproductive age (15-49 years)",
    "HIGH RISK",
    "Method 1b (Level 4-6 reporting-rate weighting); KHIS Aggregate calibration to ANC Level 4-6 annual target population (per year)",
    as.character(KHIS_ANC_L46_TARGET_ANNUAL),
    if (exists("bayesian_condition_summary")) "BYM2 spatial INLA (county random effects), per condition x reporting mode - see Condition_Burden_Bayesian" else "Not run",
    "CEMA warehouse (national, reproductive-age female, by county/year/age)",
    paste(NEW_CONDITIONS$condition, collapse = "; "),
    "DHIS2 M&M tracker 2022-2025",
    paste(DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end),
    format(Sys.Date(), "%d %B %Y")
  )
)
write_sheet(wb, "Metadata", metadata)

saveWorkbook(wb, OUTPUT_FILE, overwrite = TRUE)

cat("\n", rep("=", 100), "\n", sep = "")
cat("✅ SAVED:", normalizePath(OUTPUT_FILE), "\n")
cat(rep("=", 100), "\n\n", sep = "")
