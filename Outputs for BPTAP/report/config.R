## Config -- file paths and packages used by app.R
## Paths are relative to this "report" folder, so run app.R with the
## working directory set to "report" (in RStudio: open app.R, then
## Session > Set Working Directory > To Source File Location).

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(tidyverse, readxl, janitor, openxlsx,readr, here, lubridate, scales, knitr, kableExtra, ggplot2, patchwork, string)

CONFIG <- list(
  cleaned_scores_file = "outputs/BPTAP_Weighted_Scoring_Report.xlsx",
  criteria_weights_file = "outputs/weights_file.csv",
  output_dir = "outputs",
  # A second, older copy of the workbook has been living one folder up
  # (in "Outputs for BPTAP" itself, outside this "report" folder) since
  # before app.R existed -- easy to open by mistake and see stale,
  # pre-fix numbers. app.R now overwrites it too on every run so both
  # copies always agree.
  publish_dir = "..",
  report_date = Sys.Date()
)

dir.create(CONFIG$output_dir, showWarnings = FALSE, recursive = TRUE)

message("Config loaded. Report date: ", CONFIG$report_date)

