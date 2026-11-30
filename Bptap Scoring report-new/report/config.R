## Config -- file paths and packages used by app.R
## Paths are relative to this "report" folder, so run app.R with the
## working directory set to "report" (in RStudio: open app.R, then
## Session > Set Working Directory > To Source File Location).

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(tidyverse, readxl, janitor, openxlsx)

CONFIG <- list(
  cleaned_scores_file = "../data/cleaned scores.xlsx",
  criteria_weights_file = "../data/Final weights.xlsx",
  output_dir = "outputs",
  report_date = Sys.Date()
)

dir.create(CONFIG$output_dir, showWarnings = FALSE, recursive = TRUE)

message("Config loaded. Report date: ", CONFIG$report_date)
