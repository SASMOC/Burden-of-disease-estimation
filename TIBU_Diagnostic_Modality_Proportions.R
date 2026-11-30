# =============================================================================
# TIBU / DSTB register -- proportion of registered TB patients who had each
# diagnostic modality performed (Chest X-ray, GeneXpert, Culture, Smear
# microscopy, LF-LAM, TB LAMP).
#
# Data source note: this project's only INDIVIDUAL-PATIENT-LEVEL TIBU-derived
# dataset with diagnostic-modality detail is "DSTB_Register_20260219_No_Patient_
# Name.xlsx" -- a de-identified Kirinyaga COUNTY TB register (used elsewhere in
# this project, e.g. INTERV-HIV-PRG-2026-04-0005-TB-LAM-AHD-Screening.R, as a
# county-level proxy, explicitly NOT a national figure). The aggregated national
# "tibu-data.rds" / "TIBU data analysis.R" pipeline only carries County/Year/
# Gender/AgeGroup/Cases/Deaths -- no diagnostic-test fields -- so it cannot
# answer this question at all; this script uses the DSTB register instead and
# the result is Kirinyaga-county-specific, not a national TIBU proportion.
# =============================================================================

library(readxl)
library(dplyr)

f <- "DSTB_Register_20260219_No_Patient_Name.xlsx"
d <- read_excel(f)
n_total <- nrow(d)

cat("=== TIBU/DSTB Register (Kirinyaga County) -- Diagnostic Modality Coverage ===\n")
cat("Total registered TB patients:", format(n_total, big.mark = ","), "\n\n")

done_labels <- list(
  Xray = c("Abnormal suggestive of TB", "Abnormal Other", "Done awaiting results", "Normal"),
  `Gene Expert` = c("Done No Results", "Invalid/no result/error",
                     "MTB detected, Rifampicin resistance detected",
                     "MTB detected, Rifampicin resistance indeterminate",
                     "MTB detected, Rifampicin resistance not detected",
                     "MTB not detected"),
  `Culture Result` = c("Contaminated", "Done No Results", "Growth", "No Growth"),
  `0th Month Result` = c("Neg", "Pos"),
  `LF LAM` = c("Negative", "Positive")
)

summarise_modality <- function(col_name, done_vals) {
  vals <- d[[col_name]]
  n_done <- sum(vals %in% done_vals, na.rm = TRUE)
  n_not_done <- sum(!is.na(vals) & !(vals %in% done_vals) & !(vals %in% c("Not Applicable")), na.rm = TRUE)
  n_na <- sum(is.na(vals))
  n_not_applicable <- sum(vals == "Not Applicable", na.rm = TRUE)
  tibble(
    Diagnostic_Modality = col_name,
    N_Done = n_done,
    Pct_Done_of_All_Registered = round(100 * n_done / n_total, 1),
    N_NotDone = n_not_done,
    N_NotApplicable = n_not_applicable,
    N_Missing_NA = n_na,
    Pct_Done_of_Recorded = round(100 * n_done / (n_total - n_na), 1)
  )
}

modality_summary <- bind_rows(lapply(names(done_labels), function(cn) {
  summarise_modality(cn, done_labels[[cn]])
}))

# TB LAMP is entirely NA in this register (field not used/not captured)
modality_summary <- bind_rows(modality_summary, tibble(
  Diagnostic_Modality = "TB LAMP",
  N_Done = sum(d$`TB LAMP` %in% c("Negative", "Positive"), na.rm = TRUE),
  Pct_Done_of_All_Registered = round(100 * sum(d$`TB LAMP` %in% c("Negative", "Positive"), na.rm = TRUE) / n_total, 1),
  N_NotDone = sum(d$`TB LAMP` == "Not done", na.rm = TRUE),
  N_NotApplicable = sum(d$`TB LAMP` == "Not Applicable", na.rm = TRUE),
  N_Missing_NA = sum(is.na(d$`TB LAMP`)),
  Pct_Done_of_Recorded = ifelse((n_total - sum(is.na(d$`TB LAMP`))) == 0, NA,
                                 round(100 * sum(d$`TB LAMP` %in% c("Negative", "Positive"), na.rm = TRUE) /
                                         (n_total - sum(is.na(d$`TB LAMP`))), 1))
))

print(modality_summary, width = Inf)

cat("\nNote on 'Pct_Done_of_All_Registered' vs 'Pct_Done_of_Recorded':\n")
cat("  - 'of_All_Registered' uses the full 7,731-patient register as the denominator (most\n")
cat("    conservative reading -- treats missing/blank as 'not confirmed done').\n")
cat("  - 'of_Recorded' excludes rows where the field itself is blank (NA) -- i.e. among\n")
cat("    patients for whom this field was actually completed in the register, what share\n")
cat("    were positively marked as done. This is the more generous reading, and for fields\n")
cat("    with heavy missingness (Culture, LF-LAM) the two numbers diverge a lot -- report\n")
cat("    both rather than picking one.\n")

dir.create("Outputs", showWarnings = FALSE)
stamp <- format(Sys.Date(), "%Y%m%d")
out_csv <- file.path("Outputs", paste0("TIBU_DSTB_Kirinyaga_Diagnostic_Modality_Proportions_", stamp, ".csv"))
readr::write_csv(modality_summary, out_csv)
cat("\nSaved:", out_csv, "\n")
