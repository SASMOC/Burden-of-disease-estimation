## Inter-rater Reliability Analysis
## Weighted ICC (average of 9 raters) from the criteria-weighted per-reviewer
## score, using Reference and Reviewer as random intercepts. Reads from the
## same "Data used" / "Weights" sheets that BPTAP_Weighted_Scoring_Report.xlsx
## already carries -- run final_ranking.R (or any package ranking script)
## first if that file is missing or stale.

this_file_dir <- (function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_flag <- "--file="
  match <- grep(file_flag, args)
  if (length(match) > 0) {
    # Rscript mangles spaces in the script path to "~+~" in --file= and
    # never decodes them back (a long-standing quirk on macOS) -- undo it
    # before treating this as a real path
    file_path <- gsub("~+~", " ", sub(file_flag, "", args[match]), fixed = TRUE)
    return(dirname(normalizePath(file_path)))
  }
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    ctx_path <- rstudioapi::getActiveDocumentContext()$path
    if (nzchar(ctx_path)) return(dirname(normalizePath(ctx_path)))
  }
  getwd()
})()
setwd(this_file_dir)

source("config.R")

library(readxl)
library(dplyr)
library(tidyr)
library(lme4)
library(lmerTest)

# 1. Read the data and the weights sheet
weighted_report_path <- file.path(CONFIG$output_dir, "BPTAP_Weighted_Scoring_Report.xlsx")
data_raw    <- read_excel(weighted_report_path, sheet = "Data used")
weights_raw <- read_excel(weighted_report_path, sheet = "Weights")

# 2. Create a clean weights vector with names matching your data columns
#    First, average Morbidity & Mortality into a single BoD column
data_processed <- data_raw %>%
  mutate(
    BoD = (`Burden of Disease (Morbidity)` + `Burden of Disease (Mortality)`) / 2
  )

# 3. Define the 12 criteria columns (in the exact order they appear in your data)
criteria_data <- c(
  "Clinical effectiveness",
  "Safety",
  "Quality",
  "BoD",
  "Incidence or occurrence of diseases",
  "Equity",
  "Cost-effectiveness",
  "Budgetary impact and Affordability of intervention",
  "Feasibility of implementation of the intervention",
  "Catastrophic health expenditure",
  "Access to healthcare",
  "Congruence with existing priorities in the health sector"
)

# 4. Extract weights from the weights sheet and map them to your column names
#    The weights sheet has slightly different labels (e.g., "Incidence" vs "Incidence or occurrence...")
#    We manually map them to avoid mismatches.
weight_mapping <- data.frame(
  Data_Column = criteria_data,
  Weight_Column = c(
    "Clinical effectiveness",
    "Safety",
    "Quality",
    "BoD",
    "Incidence",                        # matches "Incidence or occurrence of diseases"
    "Equity",
    "Cost-effectiveness",
    "Budget impact",                    # matches "Budgetary impact and Affordability..."
    "Feasibility",                      # matches "Feasibility of implementation..."
    "Catastrophic expenditure",         # matches "Catastrophic health expenditure"
    "Access to healthcare",
    "Congruence w/ priorities"          # matches "Congruence with existing priorities..."
  )
)

# 5. Reshape weights into a named numeric vector
weights_long <- weights_raw %>%
  pivot_longer(everything(), names_to = "Weight_Column", values_to = "Weight")

# Join with the mapping to get weights aligned to your data columns
weights_lookup <- weight_mapping %>%
  left_join(weights_long, by = "Weight_Column") %>%
  select(Data_Column, Weight)

# 6. For each Reference and Reviewer, compute the WEIGHTED average score across all 12 criteria
#    We pivot to long format, join the weights, then compute weighted mean per group.
agg_data <- data_processed %>%
  # Keep only the columns we need: Reference, Reviewer, and the 12 criteria
  select(Reference, Reviewer, all_of(criteria_data)) %>%
  # Pivot to long format so each criterion gets its own row
  pivot_longer(cols = all_of(criteria_data), names_to = "Data_Column", values_to = "Score") %>%
  # Attach the correct weight to each criterion
  left_join(weights_lookup, by = "Data_Column") %>%
  # Group by Reference and Reviewer, then calculate weighted average
  group_by(Reference, Reviewer) %>%
  summarise(
    AvgScore = weighted.mean(Score, w = Weight, na.rm = TRUE),
    .groups = "drop"
  )

# 7. Fit multilevel model (Reference and Reviewer as random intercepts)
model <- lmer(AvgScore ~ 1 + (1 | Reference) + (1 | Reviewer), data = agg_data)

# 8. Extract variance components
var_comp <- as.data.frame(VarCorr(model))
ref_var <- var_comp$vcov[var_comp$grp == "Reference"]
rater_var <- var_comp$vcov[var_comp$grp == "Reviewer"]
res_var <- attr(VarCorr(model), "sc")^2

# 9. Calculate ICC for the AVERAGE of your 9 raters
n_raters <- 9
icc_avg <- ref_var / (ref_var + (rater_var + res_var) / n_raters)

# 10. Print the final result
cat("Weighted Inter-rater reliability (ICC for average of 9 raters) =", round(icc_avg, 3), "\n")

#######
## Save code + output

## The exact model output, for the record
model_summary_path <- file.path(CONFIG$output_dir, "Interrater_Reliability_Model_Summary.txt")
sink(model_summary_path)
cat("Weighted Inter-rater Reliability Analysis\n")
cat("Report date:", as.character(Sys.Date()), "\n")
cat("Source:", weighted_report_path, "\n\n")
cat("=== Model ===\n")
print(model)
cat("\n=== Variance components ===\n")
print(var_comp)
cat("\nReference variance:", ref_var, "\n")
cat("Reviewer (rater) variance:", rater_var, "\n")
cat("Residual variance:", res_var, "\n")
cat("Number of raters (n_raters):", n_raters, "\n\n")
cat("=== Result ===\n")
cat("Weighted Inter-rater reliability (ICC for average of", n_raters, "raters) =", round(icc_avg, 3), "\n")
sink()
message("Wrote ", model_summary_path)

## The per-Reference x Reviewer weighted average scores the model was fit on
agg_data_path <- file.path(CONFIG$output_dir, "Interrater_Reliability_Aggregated_Scores.csv")
readr::write_csv(agg_data, agg_data_path)
message("Wrote ", agg_data_path)

## A one-row summary table (variance components + ICC), for easy reuse elsewhere
icc_summary <- data.frame(
  report_date = Sys.Date(),
  n_references = dplyr::n_distinct(agg_data$Reference),
  n_reviewers = dplyr::n_distinct(agg_data$Reviewer),
  n_raters_for_icc = n_raters,
  reference_variance = ref_var,
  reviewer_variance = rater_var,
  residual_variance = res_var,
  icc_avg_9_raters = icc_avg
)
icc_summary_path <- file.path(CONFIG$output_dir, "Interrater_Reliability_Summary.csv")
readr::write_csv(icc_summary, icc_summary_path)
message("Wrote ", icc_summary_path)
