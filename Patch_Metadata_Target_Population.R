# =============================================================================
# Patch_Metadata_Target_Population.R
# Propagates the revised TARGET_POPULATION / INTERVENTION_RATIONALE strings
# (edited directly in the 8 source .R scripts) into the Metadata tab of the
# already-generated Outputs/*.xlsx workbooks, without re-running the full
# (heavy) burden-of-disease pipeline - TARGET_POPULATION/INTERVENTION_RATIONALE
# are descriptive metadata only and do not feed the DALY/PAF calculations.
# =============================================================================

suppressMessages({
  library(openxlsx)
})

extract_r_string_var <- function(file, varname) {
  lines <- readLines(file, warn = FALSE)
  start <- grep(paste0("^", varname, " <- paste\\("), lines)[1]
  if (is.na(start)) stop("Could not find ", varname, " in ", file)
  end <- start - 1 + which(grepl("^\\)", lines[start:length(lines)]))[1]
  block <- paste(lines[start:end], collapse = "\n")
  eval(parse(text = block))
}

jobs <- list(
  list(script = "INTERV-HIV-PRG-2026-04-0003-HIV-Viral-Load-Testing.R",
       workbook = "Outputs/INTERV-HIV-PRG-2026-04-0003_HIV_Viral_Load_Testing_20260823.xlsx"),
  list(script = "INTERV-HIV-PRG-2026-04-0005-TB-LAM-AHD-Screening.R",
       workbook = "Outputs/INTERV-HIV-PRG-2026-04-0005_TB_LAM_AHD_Screening_20260823.xlsx"),
  list(script = "INTERV-HIV-PRG-2026-04-0006-CD4-Count-AHD-Staging.R",
       workbook = "Outputs/INTERV-HIV-PRG-2026-04-0006_CD4_Count_AHD_Staging_20260823.xlsx"),
  list(script = "INTERV-TB-PRG-2026-04-0001-Chest-Xray-TB-Screening.R",
       workbook = "Outputs/INTERV-TB-PRG-2026-04-0001_Chest_Xray_TB_Screening_20260820.xlsx"),
  list(script = "INTERV-TB-PRG-2026-04-0005-Spirometry-COPD-Asthma.R",
       workbook = "Outputs/INTERV-TB-PRG-2026-04-0005_Spirometry_COPD_Asthma_20260820.xlsx"),
  list(script = "INTERV-TB-PRG-2026-04-0006-Leprosy-Slit-Skin-Smear.R",
       workbook = "Outputs/INTERV-TB-PRG-2026-04-0006_Leprosy_Slit_Skin_Smear_20260820.xlsx"),
  list(script = "INTERV-TB-PRG-2026-04-0007-Leprosy-Skin-Biopsy.R",
       workbook = "Outputs/INTERV-TB-PRG-2026-04-0007_Leprosy_Skin_Biopsy_20260819.xlsx"),
  list(script = "INTERV-TB-PRG-2026-04-0008-Leprosy-MDT.R",
       workbook = "Outputs/INTERV-TB-PRG-2026-04-0008_Leprosy_MDT_20260820.xlsx")
)

for (job in jobs) {
  cat("\n[PATCH]", job$workbook, "\n")

  new_target <- extract_r_string_var(job$script, "TARGET_POPULATION")
  new_rationale <- extract_r_string_var(job$script, "INTERVENTION_RATIONALE")

  wb <- loadWorkbook(job$workbook)
  meta <- read.xlsx(job$workbook, sheet = "Metadata")

  target_row <- which(meta$Parameter == "Target Population")
  rationale_row <- which(meta$Parameter == "Rationale")

  if (length(target_row) == 1) {
    writeData(wb, sheet = "Metadata", x = new_target,
              startRow = target_row + 1, startCol = 2, colNames = FALSE)
    cat("   Target Population row updated (row", target_row + 1, ")\n")
  } else {
    warning("   Could not locate unique 'Target Population' row in ", job$workbook)
  }

  if (length(rationale_row) == 1) {
    writeData(wb, sheet = "Metadata", x = new_rationale,
              startRow = rationale_row + 1, startCol = 2, colNames = FALSE)
    cat("   Rationale row updated (row", rationale_row + 1, ")\n")
  } else {
    warning("   Could not locate unique 'Rationale' row in ", job$workbook)
  }

  saveWorkbook(wb, job$workbook, overwrite = TRUE)
}

# -----------------------------------------------------------------------------
# CD4 workbook: also patch the CD4_Triangulation_Comparison table's
# Intervention_Brief_Target_Population column (61000 -> 240000)
# -----------------------------------------------------------------------------

cd4_wb_path <- "Outputs/INTERV-HIV-PRG-2026-04-0006_CD4_Count_AHD_Staging_20260823.xlsx"
cat("\n[PATCH]", cd4_wb_path, "- CD4_Triangulation_Comparison tab\n")

cd4_tri <- read.xlsx(cd4_wb_path, sheet = "CD4_Triangulation_Comparison")
col_idx <- which(names(cd4_tri) == "Intervention_Brief_Target_Population")
cat("   Rows to update:", nrow(cd4_tri), " | column index:", col_idx, "\n")

wb2 <- loadWorkbook(cd4_wb_path)
writeData(wb2, sheet = "CD4_Triangulation_Comparison",
          x = rep(240000, nrow(cd4_tri)),
          startRow = 2, startCol = col_idx, colNames = FALSE)
saveWorkbook(wb2, cd4_wb_path, overwrite = TRUE)
cat("   Intervention_Brief_Target_Population column updated to 240,000.\n")

cat("\nAll Metadata patches applied.\n")
