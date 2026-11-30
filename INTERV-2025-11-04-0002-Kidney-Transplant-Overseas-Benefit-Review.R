# =============================================================================
# INTERV-2025-11-04-0002 - INTERVENTION REVIEW - COMPLETE IMPLEMENTATION
# Review of SHA Exclusion of Kidney Transplants from Overseas Benefit
# (ABO-Incompatible and Repeat Transplants)
# =============================================================================
# NAME: Review of SHA Exclusion of Kidney Transplants from Overseas Benefit
#       (ABO-Incompatible and Repeat Transplants)
# RATIONALE: ABO-incompatible and repeat transplants not explicitly named in
#            overseas benefit; small eligible population; manageable budget
#            impact.
# DECISION STATUS: Proceeds to panel for appraisal.
# TARGET POPULATION: Small subset of ESRD patients requiring high-complexity
#            kidney transplantation: those needing ABO-incompatible
#            transplants or re-transplantation after prior graft failure.
# ICD-11: GB61.[3-5] (Renal package)
#         GB61.3 - Chronic kidney disease stage 3
#         GB61.4 - Chronic kidney disease stage 4
#         GB61.5 - Chronic kidney disease stage 5
# DATA SOURCES: Overseas Treatment Data 2018-2023 (HBTAP) + GoPs issued
#         Feb-Sep 2024
# NOTE: This is a utilization / cost-impact review to support a panel
#       decision, NOT a DALY burden-of-disease estimate - the source data
#       has no incidence/prevalence denominator suitable for DALYs, and the
#       intervention rationale concerns population size and budget impact.
# =============================================================================

# -----------------------------------------------------------------------------
# 0. ENVIRONMENT SETUP & DEPENDENCIES
# -----------------------------------------------------------------------------
rm(list = ls())
gc()

required_packages <- c(
  "tidyverse", "openxlsx", "lubridate", "janitor", "scales",
  "stringr", "readxl", "here", "ggplot2", "patchwork"
)
for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

options(scipen = 999, digits = 4, stringsAsFactors = FALSE, width = 120)

# -----------------------------------------------------------------------------
# 1. INTERVENTION CONFIGURATION
# -----------------------------------------------------------------------------
INTERVENTION <- list(
  code  = "INTERV-2025-11-04-0002",
  name  = "Review of SHA Exclusion of Kidney Transplants from Overseas Benefit (ABO-Incompatible and Repeat Transplants)",
  rationale = "ABO-incompatible and repeat transplants not explicitly named in overseas benefit; small eligible population; manageable budget impact.",
  decision_status = "Proceeds to panel for appraisal.",
  target_population = "Small subset of ESRD patients requiring high-complexity kidney transplantation: those needing ABO-incompatible transplants or re-transplantation after prior graft failure.",
  icd11 = "GB61.[3-5]",
  package = "Renal package",
  icd_codes = c(
    "GB61.3" = "Chronic kidney disease stage 3",
    "GB61.4" = "Chronic kidney disease stage 4",
    "GB61.5" = "Chronic kidney disease stage 5"
  ),
  year_start = 2018,
  year_end   = 2024
)

intervention <- tribble(
  ~`Intervention No`, ~intervention_name,
  INTERVENTION$code, INTERVENTION$name
)

OUTPUT_CONFIG <- list(
  dir        = "Outputs",
  chart_dir  = "Outputs/charts_kidney_overseas",
  prefix     = "Kidney Transplant Overseas Benefit Review",
  date_stamp = format(Sys.Date(), "%Y%m%d")
)
if (!dir.exists(OUTPUT_CONFIG$dir)) dir.create(OUTPUT_CONFIG$dir, recursive = TRUE)
if (!dir.exists(OUTPUT_CONFIG$chart_dir)) dir.create(OUTPUT_CONFIG$chart_dir, recursive = TRUE)

OUTPUT_FILE <- file.path(
  OUTPUT_CONFIG$dir,
  paste0(OUTPUT_CONFIG$prefix, "_", OUTPUT_CONFIG$date_stamp, ".xlsx")
)

# -----------------------------------------------------------------------------
# 2. HELPER FUNCTIONS
# -----------------------------------------------------------------------------
safe_div <- function(num, den) ifelse(is.na(den) | den == 0, 0, num / den)
fmt_n <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ",")
fmt_money <- function(x) paste0(formatC(round(x, 0), format = "f", digits = 0, big.mark = ","))

#' Parse a GOP date that may be an Excel serial number (as text) or a
#' dd/mm/yyyy string - both forms are present in the GoPs 2024 file.
parse_gop_date <- function(x) {
  is_serial <- grepl("^[0-9]{4,6}$", x)
  out <- as.Date(rep(NA_character_, length(x)))
  out[is_serial]  <- as.Date(as.numeric(x[is_serial]), origin = "1899-12-30")
  out[!is_serial] <- lubridate::dmy(x[!is_serial], quiet = TRUE)
  out
}

#' Classify a kidney-related overseas-treatment record into a mutually
#' exclusive tier based on free-text diagnosis/treatment/procedure fields.
#' Priority order matters: more specific tiers are matched first.
classify_kidney_record <- function(text) {
  t <- str_to_lower(text)
  case_when(
    str_detect(t, "second kidney|third kidney|repeat.*(kidney|renal)|re-?transplant.*(kidney|renal)|(kidney|renal).*re-?transplant") ~ "Repeat / Re-transplant",
    str_detect(t, "abo.?incompat|desensiti|high immunological risk") ~ "ABO-Incompatible / High Immunological Risk",
    str_detect(t, "post.*(kidney|renal|ktp)|review.*(kidney|renal|ktp)|ktp drugs|ktp medication") ~ "Post-Transplant Follow-up",
    str_detect(t, "(kidney|renal).*transplant|transplant.*(kidney|renal)|\\bktp\\b") ~ "Kidney Transplant (Standard/First)",
    str_detect(t, "donor nephrectomy|kidney donor") ~ "Living Donor (Nephrectomy)",
    str_detect(t, "chronic kidney disease|end stage renal|end stage kidney|\\bckd\\b") ~ "CKD / ESRD (Non-Transplant)",
    TRUE ~ "Other Renal/Urology"
  )
}

is_target_population <- function(tier) {
  tier %in% c("Repeat / Re-transplant", "ABO-Incompatible / High Immunological Risk")
}

#' Tag each record with an ICD-11 code from the Renal package (GB61.3-5).
#' Explicit CKD-stage wording in the text is matched first; otherwise a
#' clinically-informed default is applied by tier. Kidney transplantation
#' (repeat, ABO-incompatible, standard, or its follow-up) is only clinically
#' indicated for ESRD, i.e. CKD stage 5 (GB61.5) - so all transplant-related
#' tiers default there unless the text says otherwise. Non-CKD tiers (living
#' donor, other renal/urology) are not part of the GB61.3-5 range and are
#' left uncoded (NA).
tag_icd11 <- function(text, tier) {
  t <- str_to_lower(text)
  case_when(
    str_detect(t, "stage\\s*v\\b|stage\\s*5\\b") ~ "GB61.5",
    str_detect(t, "stage\\s*iv\\b|stage\\s*4\\b")  ~ "GB61.4",
    str_detect(t, "stage\\s*iii\\b|stage\\s*3\\b")  ~ "GB61.3",
    tier %in% c("Repeat / Re-transplant", "ABO-Incompatible / High Immunological Risk",
                "Kidney Transplant (Standard/First)", "Post-Transplant Follow-up",
                "CKD / ESRD (Non-Transplant)") ~ "GB61.5",
    TRUE ~ NA_character_
  )
}

icd11_label_lookup <- INTERVENTION$icd_codes

# -----------------------------------------------------------------------------
# 3. LOAD DATA
# -----------------------------------------------------------------------------
cat("\n", rep("=", 100), "\n", sep = "")
cat("KIDNEY TRANSPLANT OVERSEAS BENEFIT REVIEW -", INTERVENTION$code, "\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("[1] Loading source data...\n")

F1 <- "~/Downloads/OVERSEAS TREATMENT DATA 2018_2023 for HBTAP.xlsx"
F2 <- "~/Downloads/GoPs ISSUED BETWEEN FEBRUARY - SEPTEMBER 2024.xlsx"

overseas_2018_2023 <- read_excel(F1, sheet = "ot") %>% clean_names()
gops_2024          <- read_excel(F2, sheet = "GoPs ISSUED FEB-SEP.24", col_types = "text") %>% clean_names()

cat("   Overseas Treatment 2018-2023 records:", nrow(overseas_2018_2023), "\n")
cat("   GoPs Feb-Sep 2024 records:", nrow(gops_2024), "\n")

# -----------------------------------------------------------------------------
# 4. CLEAN & STANDARDISE EACH SOURCE
# -----------------------------------------------------------------------------
cat("\n[2] Cleaning and standardising data...\n")

ot_clean <- overseas_2018_2023 %>%
  filter(!is.na(treatment_plan)) %>%
  mutate(
    source_period  = "2018-2023 (Overseas Treatment Data)",
    travel_date     = as.Date(travel_date),
    year            = year(travel_date),
    diagnosis_text  = treatment_plan,
    gop_amount_usd  = as.numeric(gop_amount_usd),
    gop_amount_kes  = as.numeric(gop_kshs),
    scheme          = scheme,
    hospital        = str_trim(hospital),
    country         = NA_character_,
    gender          = gender
  )

gop_clean <- gops_2024 %>%
  filter(!is.na(diagnosis) | !is.na(procedure_referred_for)) %>%
  mutate(
    source_period  = "Feb-Sep 2024 (GoPs Issued)",
    travel_date     = parse_gop_date(gop_dated),
    year            = year(travel_date),
    diagnosis_text  = paste(coalesce(diagnosis, ""), coalesce(procedure_referred_for, "")),
    gop_amount_usd  = NA_real_,
    gop_amount_kes  = as.numeric(gop_amount),
    scheme          = scheme,
    hospital        = str_trim(overseas_hospital),
    country         = str_to_title(country),
    gender          = NA_character_
  )

# -----------------------------------------------------------------------------
# 5. FILTER TO KIDNEY DISEASE ONLY & CLASSIFY
# -----------------------------------------------------------------------------
cat("\n[3] Filtering to kidney disease records and classifying...\n")

kidney_keep_cols <- c("source_period", "travel_date", "year", "diagnosis_text",
                       "gop_amount_usd", "gop_amount_kes", "scheme", "hospital",
                       "country", "gender")

kidney_ot  <- ot_clean  %>% filter(str_detect(str_to_lower(diagnosis_text), "kidney|renal|nephro")) %>% dplyr::select(all_of(kidney_keep_cols))
kidney_gop <- gop_clean %>% filter(str_detect(str_to_lower(diagnosis_text), "kidney|renal|nephro")) %>% dplyr::select(all_of(kidney_keep_cols))

kidney_all <- bind_rows(kidney_ot, kidney_gop) %>%
  mutate(
    tier = classify_kidney_record(diagnosis_text),
    is_target = is_target_population(tier),
    icd11_code  = tag_icd11(diagnosis_text, tier),
    icd11_label = if_else(is.na(icd11_code), NA_character_,
                           paste0(icd11_code, " - ", icd11_label_lookup[icd11_code])),
    gender = na_if(str_to_title(str_trim(gender)), "")
  ) %>%
  filter(year >= INTERVENTION$year_start | is.na(year))

cat("   Kidney-related records (2018-2023):", nrow(kidney_ot), "\n")
cat("   Kidney-related records (Feb-Sep 2024):", nrow(kidney_gop), "\n")
cat("   Combined kidney-disease dataset:", nrow(kidney_all), "\n")

cat("\n   Classification breakdown:\n")
print(kidney_all %>% count(tier, sort = TRUE))

cat("\n   ICD-11 code breakdown:\n")
print(kidney_all %>% count(icd11_label, sort = TRUE))

# -----------------------------------------------------------------------------
# 6. METRIC 1 - OVERALL SUMMARY
# -----------------------------------------------------------------------------
cat("\n[4] Computing overall summary metrics...\n")

overall_summary <- kidney_all %>%
  group_by(tier) %>%
  summarise(
    Records = n(),
    Total_GOP_USD = sum(gop_amount_usd, na.rm = TRUE),
    Mean_GOP_USD  = round(mean(gop_amount_usd, na.rm = TRUE), 0),
    Total_GOP_KES = sum(gop_amount_kes, na.rm = TRUE),
    Mean_GOP_KES  = round(mean(gop_amount_kes, na.rm = TRUE), 0),
    .groups = "drop"
  ) %>%
  arrange(desc(Records))

total_kidney_records   <- nrow(kidney_all)
total_transplant_records <- kidney_all %>% filter(tier %in% c("Repeat / Re-transplant", "ABO-Incompatible / High Immunological Risk", "Kidney Transplant (Standard/First)")) %>% nrow()

# -----------------------------------------------------------------------------
# 7. METRIC 2 - TARGET POPULATION (the actual "small eligible population")
# -----------------------------------------------------------------------------
cat("\n[5] Computing target-population metrics (ABO-incompatible + repeat transplant)...\n")

target_population <- kidney_all %>% filter(is_target)

target_population_summary <- tibble(
  Metric = c(
    "Total kidney-disease overseas records (2018 - Sep 2024)",
    "Total kidney TRANSPLANT records (all types)",
    "Target population: Repeat / Re-transplant",
    "Target population: ABO-Incompatible / High Immunological Risk",
    "Target population: COMBINED (repeat + ABO-incompatible)",
    "Target population as % of all kidney transplant records",
    "Target population as % of all kidney-disease records",
    "Average target-population cases per year (2018-2023 window)"
  ),
  Value = c(
    fmt_n(total_kidney_records),
    fmt_n(total_transplant_records),
    fmt_n(sum(target_population$tier == "Repeat / Re-transplant")),
    fmt_n(sum(target_population$tier == "ABO-Incompatible / High Immunological Risk")),
    fmt_n(nrow(target_population)),
    paste0(round(safe_div(nrow(target_population), total_transplant_records) * 100, 1), "%"),
    paste0(round(safe_div(nrow(target_population), total_kidney_records) * 100, 1), "%"),
    fmt_n(nrow(target_population %>% filter(year >= 2018 & year <= 2023)) / 6)
  )
)

# -----------------------------------------------------------------------------
# 8. METRIC 3 - BUDGET / COST IMPACT
# -----------------------------------------------------------------------------
cat("\n[6] Computing budget impact metrics...\n")

cost_summary <- kidney_all %>%
  mutate(population_group = if_else(is_target, "Target population (ABO-incompatible + repeat)", "Other kidney-disease overseas cases")) %>%
  group_by(population_group) %>%
  summarise(
    Records = n(),
    Total_GOP_USD = sum(gop_amount_usd, na.rm = TRUE),
    Mean_GOP_USD  = round(mean(gop_amount_usd, na.rm = TRUE), 0),
    Median_GOP_USD = round(median(gop_amount_usd, na.rm = TRUE), 0),
    Total_GOP_KES = sum(gop_amount_kes, na.rm = TRUE),
    Mean_GOP_KES  = round(mean(gop_amount_kes, na.rm = TRUE), 0),
    Median_GOP_KES = round(median(gop_amount_kes, na.rm = TRUE), 0),
    .groups = "drop"
  )

annual_budget_impact <- target_population %>%
  filter(!is.na(year)) %>%
  group_by(year) %>%
  summarise(
    Cases = n(),
    Total_GOP_USD = sum(gop_amount_usd, na.rm = TRUE),
    Total_GOP_KES = sum(gop_amount_kes, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(year)

# -----------------------------------------------------------------------------
# 9. METRIC 4 - ANNUAL TREND (all kidney disease + transplant subtypes)
# -----------------------------------------------------------------------------
cat("\n[7] Computing annual trend metrics...\n")

annual_trend <- kidney_all %>%
  filter(!is.na(year)) %>%
  group_by(year, tier) %>%
  summarise(Records = n(), .groups = "drop") %>%
  pivot_wider(names_from = tier, values_from = Records, values_fill = 0) %>%
  arrange(year)

annual_trend_target_vs_other <- kidney_all %>%
  filter(!is.na(year)) %>%
  mutate(population_group = if_else(is_target, "Target population", "Other kidney-disease cases")) %>%
  group_by(year, population_group) %>%
  summarise(Records = n(), .groups = "drop")

# -----------------------------------------------------------------------------
# 10. METRIC 5 - SCHEME & HOSPITAL BREAKDOWN (target population)
# -----------------------------------------------------------------------------
cat("\n[8] Computing scheme and hospital breakdown for target population...\n")

scheme_breakdown <- target_population %>%
  group_by(scheme) %>%
  summarise(
    Cases = n(),
    Total_GOP_USD = sum(gop_amount_usd, na.rm = TRUE),
    Total_GOP_KES = sum(gop_amount_kes, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(Cases))

hospital_breakdown <- target_population %>%
  group_by(hospital) %>%
  summarise(
    Cases = n(),
    Total_GOP_USD = sum(gop_amount_usd, na.rm = TRUE),
    Total_GOP_KES = sum(gop_amount_kes, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(Cases))

country_breakdown <- target_population %>%
  filter(!is.na(country)) %>%
  group_by(country) %>%
  summarise(Cases = n(), .groups = "drop") %>%
  arrange(desc(Cases))

gender_breakdown_target <- target_population %>%
  filter(!is.na(gender)) %>%
  group_by(gender) %>%
  summarise(
    Cases = n(),
    Total_GOP_USD = sum(gop_amount_usd, na.rm = TRUE),
    Total_GOP_KES = sum(gop_amount_kes, na.rm = TRUE),
    .groups = "drop"
  )

# -----------------------------------------------------------------------------
# 10b. GENDER BREAKDOWN (full kidney-disease cohort, all tiers)
# -----------------------------------------------------------------------------
# NOTE: Gender is only recorded in the 2018-2023 Overseas Treatment source
# (File 1). The Feb-Sep 2024 GoPs file (File 2) does not capture patient
# gender, so those 14 records are excluded here and flagged separately.
cat("\n[8b] Computing gender breakdown (full cohort, by tier)...\n")

gender_data_coverage <- kidney_all %>%
  summarise(
    Total_records = n(),
    Records_with_gender = sum(!is.na(gender)),
    Records_missing_gender_source = sum(is.na(gender) & source_period == "Feb-Sep 2024 (GoPs Issued)")
  )

gender_breakdown_overall <- kidney_all %>%
  filter(!is.na(gender)) %>%
  group_by(gender) %>%
  summarise(
    Records = n(),
    Total_GOP_USD = sum(gop_amount_usd, na.rm = TRUE),
    Total_GOP_KES = sum(gop_amount_kes, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Pct_of_gender_known = round(safe_div(Records, sum(Records)) * 100, 1))

gender_by_tier <- kidney_all %>%
  filter(!is.na(gender)) %>%
  count(tier, gender) %>%
  pivot_wider(names_from = gender, values_from = n, values_fill = 0)

# -----------------------------------------------------------------------------
# 10c. ICD-11 CODE BREAKDOWN (Renal package, GB61.3-5)
# -----------------------------------------------------------------------------
cat("\n[8c] Computing ICD-11 code breakdown...\n")

icd11_breakdown_overall <- kidney_all %>%
  filter(!is.na(icd11_label)) %>%
  group_by(icd11_label, tier) %>%
  summarise(
    Records = n(),
    Total_GOP_USD = sum(gop_amount_usd, na.rm = TRUE),
    Total_GOP_KES = sum(gop_amount_kes, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(icd11_label, desc(Records))

icd11_breakdown_target <- target_population %>%
  filter(!is.na(icd11_label)) %>%
  group_by(icd11_label) %>%
  summarise(
    Cases = n(),
    Total_GOP_USD = sum(gop_amount_usd, na.rm = TRUE),
    Total_GOP_KES = sum(gop_amount_kes, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(Cases))

# -----------------------------------------------------------------------------
# 11. DETAIL LISTING (patient-level, for panel review)
# -----------------------------------------------------------------------------
detail_listing <- target_population %>%
  arrange(desc(travel_date)) %>%
  transmute(
    `Source Period` = source_period,
    `Travel/GOP Date` = format(travel_date, "%Y-%m-%d"),
    Year = year,
    Classification = tier,
    `ICD-11 Code` = icd11_code,
    `ICD-11 Description` = icd11_label,
    Diagnosis_Treatment = diagnosis_text,
    Scheme = scheme,
    Hospital = hospital,
    Country = country,
    Gender = coalesce(gender, "Not recorded (2024 source)"),
    `GOP (USD)` = gop_amount_usd,
    `GOP (KES)` = gop_amount_kes
  )

cat("\n=== TARGET POPULATION SUMMARY ===\n")
print(target_population_summary)

# -----------------------------------------------------------------------------
# 12. VISUALIZATIONS
# -----------------------------------------------------------------------------
cat("\n[9] Building visualizations...\n")

theme_review <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(color = "grey40"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

# 12a. Annual trend by tier (stacked bar)
p_annual_tier <- kidney_all %>%
  filter(!is.na(year)) %>%
  count(year, tier) %>%
  ggplot(aes(x = factor(year), y = n, fill = tier)) +
  geom_col() +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Overseas Kidney-Disease Referrals by Year and Classification",
       subtitle = "Kenya SHA/NHIF overseas treatment programme, 2018 - Sep 2024",
       x = "Year", y = "Number of Records", fill = "Classification") +
  theme_review +
  guides(fill = guide_legend(nrow = 3))

# 12b. Target population vs other, by year
p_target_trend <- annual_trend_target_vs_other %>%
  ggplot(aes(x = factor(year), y = Records, fill = population_group)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("Target population" = "#D95F02", "Other kidney-disease cases" = "#7570B3")) +
  labs(title = "Target Population vs. Other Kidney-Disease Cases",
       subtitle = "ABO-incompatible / repeat transplants (target) vs. all other kidney-disease referrals",
       x = "Year", y = "Number of Records", fill = NULL) +
  theme_review

# 12c. Target population share (donut)
share_df <- tibble(
  group = c("Target population\n(ABO-incompatible + repeat)", "Other kidney transplant cases"),
  value = c(nrow(target_population), max(total_transplant_records - nrow(target_population), 0))
) %>% mutate(pct = value / sum(value))

p_share <- ggplot(share_df, aes(x = 2, y = value, fill = group)) +
  geom_col(width = 1, color = "white") +
  coord_polar(theta = "y") +
  xlim(0.5, 2.5) +
  scale_fill_manual(values = c("#D95F02", "#66A3D2")) +
  geom_text(aes(label = paste0(round(pct * 100, 1), "%")), position = position_stack(vjust = 0.5), size = 5, color = "white", fontface = "bold") +
  labs(title = "Target Population Share of All Kidney Transplant Cases", fill = NULL) +
  theme_void(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 13, hjust = 0.5), legend.position = "bottom")

# 12d. Cost comparison: target population vs other (mean GOP USD)
p_cost <- cost_summary %>%
  filter(Total_GOP_USD > 0) %>%
  ggplot(aes(x = population_group, y = Mean_GOP_USD, fill = population_group)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = paste0("$", fmt_n(Mean_GOP_USD))), vjust = -0.4, fontface = "bold") +
  scale_fill_manual(values = c("Target population (ABO-incompatible + repeat)" = "#D95F02", "Other kidney-disease overseas cases" = "#7570B3")) +
  labs(title = "Average GOP Cost per Case (USD)",
       subtitle = "Target population vs. other kidney-disease overseas cases",
       x = NULL, y = "Mean GOP Amount (USD)") +
  theme_review + theme(legend.position = "none", axis.text.x = element_text(size = 9))

# 12e. Annual budget impact of target population (KES)
p_budget <- annual_budget_impact %>%
  filter(Total_GOP_KES > 0) %>%
  ggplot(aes(x = factor(year), y = Total_GOP_KES / 1e6)) +
  geom_col(fill = "#D95F02") +
  geom_text(aes(label = paste0(round(Total_GOP_KES / 1e6, 1), "M")), vjust = -0.4, size = 3.5) +
  labs(title = "Annual Budget Impact of Target Population",
       subtitle = "Total GOP amount (KES millions), ABO-incompatible + repeat transplants",
       x = "Year", y = "Total GOP (KES, millions)") +
  theme_review

# 12f. Scheme breakdown for target population
p_scheme <- scheme_breakdown %>%
  filter(Cases > 0) %>%
  mutate(scheme = fct_reorder(scheme, Cases)) %>%
  ggplot(aes(x = scheme, y = Cases)) +
  geom_col(fill = "#1A3C5E") +
  coord_flip() +
  labs(title = "Target Population by Scheme", x = NULL, y = "Cases") +
  theme_review

# 12g. Gender breakdown by tier (full cohort, where gender is recorded)
p_gender <- gender_by_tier %>%
  pivot_longer(-tier, names_to = "gender", values_to = "n") %>%
  filter(n > 0) %>%
  ggplot(aes(x = fct_reorder(tier, n, .fun = sum), y = n, fill = gender)) +
  geom_col(position = "stack") +
  coord_flip() +
  scale_fill_manual(values = c("Male" = "#1A3C5E", "Female" = "#D95F02")) +
  labs(title = "Gender Breakdown by Classification",
       subtitle = str_wrap("Gender recorded for the 2018-2023 source only (n = 73); the Feb-Sep 2024 GoPs source does not capture gender", 70),
       x = NULL, y = "Records", fill = "Gender") +
  theme_review

# 12h. ICD-11 code breakdown (Renal package, GB61.3-5)
p_icd11 <- icd11_breakdown_overall %>%
  ggplot(aes(x = icd11_label, y = Records, fill = tier)) +
  geom_col() +
  coord_flip() +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "ICD-11 Renal Package Coding (GB61.3-5)",
       subtitle = str_wrap("Kidney transplantation is clinically indicated only at ESRD (GB61.5); earlier-stage CKD wording is coded where explicit", 75),
       x = NULL, y = "Records", fill = "Classification") +
  theme_review +
  guides(fill = guide_legend(ncol = 1)) +
  theme(legend.position = "right")

chart_files <- list(
  annual_tier   = file.path(OUTPUT_CONFIG$chart_dir, "01_annual_by_classification.png"),
  target_trend  = file.path(OUTPUT_CONFIG$chart_dir, "02_target_vs_other_trend.png"),
  share         = file.path(OUTPUT_CONFIG$chart_dir, "03_target_population_share.png"),
  cost          = file.path(OUTPUT_CONFIG$chart_dir, "04_cost_comparison.png"),
  budget        = file.path(OUTPUT_CONFIG$chart_dir, "05_annual_budget_impact.png"),
  scheme        = file.path(OUTPUT_CONFIG$chart_dir, "06_scheme_breakdown.png"),
  gender        = file.path(OUTPUT_CONFIG$chart_dir, "07_gender_by_tier.png"),
  icd11         = file.path(OUTPUT_CONFIG$chart_dir, "08_icd11_breakdown.png")
)

ggsave(chart_files$annual_tier,  p_annual_tier,  width = 9, height = 6, dpi = 150)
ggsave(chart_files$target_trend, p_target_trend, width = 8, height = 5.5, dpi = 150)
ggsave(chart_files$share,        p_share,        width = 6, height = 6, dpi = 150)
ggsave(chart_files$cost,         p_cost,         width = 7, height = 5.5, dpi = 150)
ggsave(chart_files$budget,       p_budget,       width = 8, height = 5.5, dpi = 150)
ggsave(chart_files$scheme,       p_scheme,       width = 7, height = 5.5, dpi = 150)
ggsave(chart_files$gender,       p_gender,       width = 8, height = 5.5, dpi = 150)
ggsave(chart_files$icd11,        p_icd11,        width = 10, height = 5, dpi = 150)

cat("   Charts saved to:", OUTPUT_CONFIG$chart_dir, "\n")

# -----------------------------------------------------------------------------
# 13. EXPORT TO EXCEL
# -----------------------------------------------------------------------------
cat("\n[10] Exporting results to Excel...\n")

wb <- createWorkbook()

header_style <- createStyle(
  fgFill = "#1A3C5E", fontColour = "#FFFFFF", textDecoration = "bold",
  halign = "center", valign = "center", border = "Bottom", borderColour = "#FFFFFF",
  fontSize = 11, fontName = "Calibri", wrapText = TRUE
)

write_sheet <- function(wb, sheet_name, data_df, include_header = TRUE) {
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)
  if (include_header) {
    writeDataTable(wb, sheet = sheet_name, x = data_df, startRow = 1,
                   tableStyle = "TableStyleMedium2", headerStyle = header_style,
                   withFilter = TRUE, bandedRows = TRUE)
  } else {
    writeData(wb, sheet = sheet_name, x = data_df, startRow = 1)
  }
  setColWidths(wb, sheet_name, cols = seq_along(names(data_df)), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)

  # WORKAROUND: openxlsx on this machine writes a stale <dimension ref="A1"/>
  # tag instead of the true used range, which makes some spreadsheet apps
  # (Numbers, LibreOffice) render the sheet as blank on open even though the
  # data is present. Recompute it manually.
  sheet_idx <- which(names(wb) == sheet_name)
  last_row <- nrow(data_df) + 1
  last_col <- max(ncol(data_df), 1)
  wb$worksheets[[sheet_idx]]$dimension <- sprintf(
    '<dimension ref="A1:%s%d"/>', int2col(last_col), last_row
  )
}

add_intervention <- function(df) {
  df %>% crossing(intervention) %>%
    dplyr::select(`Intervention No`, intervention_name, everything())
}

write_sheet(wb, "Target_Population_Summary", target_population_summary %>% add_intervention())
write_sheet(wb, "Overall_Summary", overall_summary %>% add_intervention())
write_sheet(wb, "Cost_Summary", cost_summary %>% add_intervention())
write_sheet(wb, "Annual_Budget_Impact", annual_budget_impact %>% add_intervention())
write_sheet(wb, "Annual_Trend_by_Tier", annual_trend %>% add_intervention())
write_sheet(wb, "Scheme_Breakdown", scheme_breakdown %>% add_intervention())
write_sheet(wb, "Hospital_Breakdown", hospital_breakdown %>% add_intervention())
if (nrow(country_breakdown) > 0) write_sheet(wb, "Country_Breakdown", country_breakdown %>% add_intervention())
write_sheet(wb, "Gender_Breakdown_Target", gender_breakdown_target %>% add_intervention())
write_sheet(wb, "Gender_Breakdown_Overall", gender_breakdown_overall %>% add_intervention())
write_sheet(wb, "Gender_by_Tier", gender_by_tier %>% add_intervention())
write_sheet(wb, "Gender_Data_Coverage", gender_data_coverage %>% add_intervention())
write_sheet(wb, "ICD11_Breakdown_Overall", icd11_breakdown_overall %>% add_intervention())
write_sheet(wb, "ICD11_Breakdown_Target", icd11_breakdown_target %>% add_intervention())
write_sheet(wb, "Detail_Listing", detail_listing %>% add_intervention())
write_sheet(wb, "All_Kidney_Records", kidney_all %>% mutate(travel_date = format(travel_date, "%Y-%m-%d")) %>% add_intervention())

# Charts sheet - embed all PNGs
addWorksheet(wb, "Charts", gridLines = FALSE)
img_row <- 1
for (cf in chart_files) {
  insertImage(wb, "Charts", cf, startRow = img_row, startCol = 1, width = 8, height = 5.3, units = "in")
  img_row <- img_row + 28
}

# Metadata
metadata <- tibble(
  Parameter = c(
    "Intervention No", "Intervention Name", "Rationale", "Decision Status",
    "Target Population", "ICD-11 Code", "Package",
    "ICD Sub-codes", "Data Source 1", "Data Source 2",
    "Analysis Type", "Classification Method", "ICD-11 Coding Method",
    "Gender Data Coverage", "Age Data Availability", "Time Period",
    "Date Generated", "R Version"
  ),
  Value = c(
    INTERVENTION$code, INTERVENTION$name, INTERVENTION$rationale,
    INTERVENTION$decision_status, INTERVENTION$target_population,
    INTERVENTION$icd11, INTERVENTION$package,
    paste(names(INTERVENTION$icd_codes), INTERVENTION$icd_codes, sep = " = ", collapse = "; "),
    basename(F1), basename(F2),
    "Overseas-treatment utilization & budget-impact review (not a DALY burden estimate)",
    "Free-text classification of Treatment Plan / Diagnosis / Procedure fields into mutually exclusive tiers: Repeat/Re-transplant, ABO-Incompatible/High Immunological Risk, Kidney Transplant (Standard), Post-Transplant Follow-up, Living Donor, CKD/ESRD (Non-Transplant), Other Renal/Urology",
    "Explicit CKD-stage wording in the text is matched first (GB61.3/4/5). Otherwise, transplant-related tiers (repeat, ABO-incompatible, standard, post-transplant, and unstaged CKD/ESRD) default to GB61.5, since kidney transplantation is only clinically indicated at ESRD. Living-donor and non-CKD renal/urology records are left uncoded.",
    "Gender is recorded only in the 2018-2023 Overseas Treatment source (73 kidney-disease records); the Feb-Sep 2024 GoPs source (14 records) does not capture gender - see Gender_Data_Coverage sheet",
    "NOT AVAILABLE - neither source file contains a patient age or date-of-birth field, so age-group aggregation could not be produced. 'Relationship' (Self/Dependant/Spouse) exists but is not a reliable age proxy. Age aggregation would require linking to a source with patient age/DOB.",
    paste(INTERVENTION$year_start, "-", INTERVENTION$year_end),
    format(Sys.Date(), "%d %B %Y"), as.character(getRversion())
  )
)
write_sheet(wb, "Metadata", metadata)

saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\nExcel file saved:\n  ", normalizePath(OUTPUT_FILE), "\n")

# -----------------------------------------------------------------------------
# 14. CONSOLE SUMMARY
# -----------------------------------------------------------------------------
cat("\n", rep("=", 100), "\n", sep = "")
cat("KIDNEY TRANSPLANT OVERSEAS BENEFIT REVIEW - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("KEY FINDINGS:\n")
cat("  Intervention:", INTERVENTION$code, "\n")
cat("  Total kidney-disease overseas records:", fmt_n(total_kidney_records), "\n")
cat("  Total kidney transplant records (all types):", fmt_n(total_transplant_records), "\n")
cat("  Target population (ABO-incompatible + repeat):", fmt_n(nrow(target_population)), "\n")
cat("  Target population % of all transplants:", round(safe_div(nrow(target_population), total_transplant_records) * 100, 1), "%\n")
cat("  Target population total GOP (USD):", fmt_money(sum(target_population$gop_amount_usd, na.rm = TRUE)), "\n")
cat("  Target population total GOP (KES):", fmt_money(sum(target_population$gop_amount_kes, na.rm = TRUE)), "\n\n")

cat("ANNUAL BUDGET IMPACT (target population):\n")
print(annual_budget_impact)

cat("\nOUTPUT FILES:\n")
cat("  ", normalizePath(OUTPUT_FILE), "\n")
cat("  Charts:", normalizePath(OUTPUT_CONFIG$chart_dir), "\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("ANALYSIS COMPLETE -", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

# =============================================================================
# END OF ANALYSIS
# =============================================================================

