## Final Ranking Report
## Combines every package listed in package_definitions.R (currently renal
## + hematology & oncology) into ONE cross-package ranking -- same
## combined/separate/removed treatment as each package's own report, but
## every included row (whichever package or bucket it came from) is ranked
## together against every other row.
##
## To add another package (maternal, etc.): add its entry to
## PACKAGE_DEFINITIONS in package_definitions.R -- this script picks it up
## automatically, nothing here needs to change.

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

## one package at a time -- combined+separate average scores (pre-weight)
## and explicitly-removed rows, not yet ranked
package_scores <- lapply(
  names(PACKAGE_DEFINITIONS),
  function(key) build_package_scores(cleaned_scores, cleaned_scores_original, criteria_weights, PACKAGE_DEFINITIONS[[key]], "final_ranking.R")
)

average_scores_bod <- dplyr::bind_rows(lapply(package_scores, `[[`, "average_scores_bod"))
removed_rows        <- dplyr::bind_rows(lapply(package_scores, `[[`, "removed_rows"))
scores_original      <- dplyr::bind_rows(lapply(package_scores, `[[`, "scores_original"))

## every package's rows ranked together as one table, in one pass -- not a
## concatenation of each package's own 1..n ranking
result <- rank_and_finalize(average_scores_bod, removed_rows, criteria_weights)

package_names <- vapply(PACKAGE_DEFINITIONS, function(p) p$package_name, character(1))
subtitle <- paste(package_names, collapse = " + ")

workbook <- openxlsx::createWorkbook()
write_ranking_sheet(workbook, "Final ranking", subtitle, result$ranking, result$removed)
write_weighted_scoring_sheet(workbook, "Weighted scoring", subtitle, average_scores_bod, result$weighted_scores)
write_weights_sheet(workbook, criteria_weights_original)
write_cleaned_scores_sheet(workbook, "Data used", scores_original)

xlsx_path <- file.path(CONFIG$output_dir, "Final_Ranking_Report.xlsx")
openxlsx::saveWorkbook(workbook, xlsx_path, overwrite = TRUE)
message("Wrote ", xlsx_path)
