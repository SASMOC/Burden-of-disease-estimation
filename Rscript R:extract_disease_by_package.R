
library(dplyr)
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
    package             = `Package`,
    disease_name        = `Disease/Condition Name`,
    icd11_codes         = `ICD-11 Codes`,
    target_population   = `Estimated Target Population`,
    morbidity_rank      = `Morbidity Rank (KHIS Tracker)`,
    mortality_rank      = `Mortality Rank (KHIS Tracker)`,
    observed_morbidity  = `Observed Morbidity`,
    observed_mortality  = `Observed Mortality`
  ) |>
  filter(
  !is.na(disease_name)
  )

package_list <- disease_by_package |>
  filter(!is.na(package)) |>
  split(x = _, f = _$package)

wb <- createWorkbook()
for (pkg in names(package_list)) {
  sheet_name <- substr(gsub("[\\/*?:\\[\\]]", " ", pkg), 1, 31)
  addWorksheet(wb, sheet_name)
  writeData(wb, sheet_name, package_list[[pkg]])
}
saveWorkbook(wb, out_path, overwrite = TRUE)

message("[extract_disease_by_package] Saved ", nrow(disease_by_package),
        " rows across ", length(package_list), " packages to ", out_path)

