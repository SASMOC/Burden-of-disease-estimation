## Screening & Management Ranking Report
## Screening & Management of Pre-Cancerous Lesions on its own --
## classification (combined / separate / removed) lives in
## package_definitions.R, scoring + Excel helpers live in
## ranking_functions.R. See final_ranking.R for the cross-package version
## of this same report.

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
source("ranking_functions.R")
source("package_definitions.R")

#######
## Render

cleaned_scores_original   <- load_cleaned_scores_original()
cleaned_scores            <- load_cleaned_scores(cleaned_scores_original)
criteria_weights_original <- load_criteria_weights_original()
criteria_weights          <- load_criteria_weights(criteria_weights_original)

package_def <- PACKAGE_DEFINITIONS$screening
pkg    <- build_package_scores(cleaned_scores, cleaned_scores_original, criteria_weights, package_def, "screening_ranking.R")
result <- rank_and_finalize(pkg$average_scores_bod, pkg$removed_rows, criteria_weights)

workbook <- openxlsx::createWorkbook()
write_ranking_sheet(workbook, "Screening ranking", package_def$package_name, result$ranking, result$removed)
write_weighted_scoring_sheet(workbook, "Weighted scoring", package_def$package_name, pkg$average_scores_bod, result$weighted_scores)
write_weights_sheet(workbook, criteria_weights_original)
write_cleaned_scores_sheet(workbook, "Screening data used", pkg$scores_original)

xlsx_path <- file.path(CONFIG$output_dir, "Screening_Ranking_Report.xlsx")
openxlsx::saveWorkbook(workbook, xlsx_path, overwrite = TRUE)
message("Wrote ", xlsx_path)
