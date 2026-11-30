# =============================================================================
# extract_disease_by_package.R
# Pulls ICD-11 codes + disease names per Package from the HTA "final_template"
# Google Sheet, keeping only rows that have values for Morbidity Rank,
# Mortality Rank, Target Population, Observed Morbidity and Observed Mortality.
# Saves one sheet per Package to Outputs/disease_worked_on_currently.xlsx, plus:
#  - Disease_ICD_List: every individual disease name + ICD-11 code pair,
#    parsed out of the semicolon-separated "Disease/Condition Name" field
#    (e.g. "GB61.3 - Chronic kidney disease stage 3; GB61.4 - ..."), which is
#    used as the source of truth over the separate ICD-11 Codes column since
#    that column sometimes uses shorthand ranges (e.g. "GB61. [3-5]").
#  - Summary_by_Intervention: unique disease count per intervention, derived
#    from Disease_ICD_List.
# =============================================================================

library(dplyr)
library(tidyr)
library(readxl)
library(openxlsx)

sheet_id   <- "1v593aPPd4rUYeEWQc2laANDt8cnmjBpR"
export_url <- paste0("https://docs.google.com/spreadsheets/d/", sheet_id, "/export?format=xlsx")
local_path <- "final_template.xlsx"
out_path   <- "Outputs/disease_worked_on_currently.xlsx"

download.file(export_url, local_path, mode = "wb", quiet = TRUE)

raw <- read_excel(local_path, sheet = "Final Template", skip = 1)

disease_by_package <- raw |>
  transmute(
    intervention      = `Intervention Name`,
    package           = `Package`,
    disease_name      = `Disease/Condition Name`,
    icd11_codes       = `ICD-11 Codes`,
    target_population = `Estimated Target Population`,
    morbidity_rank    = `Morbidity Rank (KHIS Tracker)`,
    mortality_rank    = `Mortality Rank (KHIS Tracker)`,
    observed_morbidity = `Observed Morbidity`,
    observed_mortality = `Observed Mortality`
  ) |>
  filter(
    !is.na(target_population),
    !is.na(morbidity_rank),
    !is.na(mortality_rank),
    !is.na(observed_morbidity),
    !is.na(observed_mortality)
  )

# Normalize package name typos/variants in the source sheet so they don't
# split into duplicate output sheets (e.g. "Mental health Pakage").
package_name_fixes <- c(
  "Mental health Pakage" = "Mental Health"
)

disease_by_package_valid <- disease_by_package |>
  filter(!is.na(package)) |>
  mutate(package = recode(package, !!!package_name_fixes))

package_list <- split(disease_by_package_valid, disease_by_package_valid$package)

# Split "CODE - Name" segments out of Disease/Condition Name, e.g.
# "GB61.3 - Chronic kidney disease stage 3; GB61.4- Chronic kidney disease
# stage 4". Falls back to code = NA when a segment doesn't follow that
# pattern (a handful of rows in the source sheet are free-text only).
parse_disease_segment <- function(seg) {
  seg <- trimws(seg)
  m <- regmatches(seg, regexec("^(\\S+)\\s*-{1,2}\\s*(.+)$", seg))[[1]]
  if (length(m) == 3 && grepl("[0-9]", m[2])) {
    return(c(code = toupper(trimws(m[2])), name = trimws(m[3])))
  }
  m <- regmatches(seg, regexec("^([0-9A-Za-z.]{2,8})[\\s:]+\\(?(.+?)\\)?$", seg))[[1]]
  if (length(m) == 3 && grepl("[0-9]", m[2])) {
    return(c(code = toupper(trimws(m[2])), name = trimws(m[3])))
  }
  c(code = NA_character_, name = seg)
}

disease_icd_list <- disease_by_package_valid |>
  filter(!is.na(disease_name)) |>
  mutate(segment = strsplit(disease_name, "[;\n]")) |>
  unnest(segment) |>
  mutate(segment = trimws(segment)) |>
  filter(segment != "") |>
  rowwise() |>
  mutate(
    icd11_code       = parse_disease_segment(segment)["code"],
    disease_condition = parse_disease_segment(segment)["name"]
  ) |>
  ungroup() |>
  distinct(package, intervention, icd11_code, disease_condition) |>
  select(package, intervention, icd11_code, disease_condition) |>
  arrange(package, intervention, icd11_code)

intervention_summary <- disease_icd_list |>
  filter(!is.na(intervention)) |>
  group_by(package, intervention) |>
  summarise(n_diseases = n_distinct(coalesce(icd11_code, disease_condition)), .groups = "drop") |>
  arrange(package, intervention)

wb <- createWorkbook()
for (pkg in names(package_list)) {
  sheet_name <- substr(gsub("[\\\\/*?:\\[\\]]", " ", pkg), 1, 31)
  addWorksheet(wb, sheet_name)
  writeData(wb, sheet_name, package_list[[pkg]])
}
addWorksheet(wb, "Disease_ICD_List")
writeData(wb, "Disease_ICD_List", disease_icd_list)
addWorksheet(wb, "Summary_by_Intervention")
writeData(wb, "Summary_by_Intervention", intervention_summary)
saveWorkbook(wb, out_path, overwrite = TRUE)

message("[extract_disease_by_package] Saved ", nrow(disease_by_package),
        " rows across ", length(package_list), " packages to ", out_path)
message("[extract_disease_by_package] ", nrow(intervention_summary),
        " interventions analysed; ",
        n_distinct(coalesce(disease_icd_list$icd11_code, disease_icd_list$disease_condition)),
        " unique disease entries overall (", sum(is.na(disease_icd_list$icd11_code)),
        " of ", nrow(disease_icd_list), " list rows had no parseable ICD-11 code)")
