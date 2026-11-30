# Final step: (re)insert chart images into Cancer_case_estimates.xlsx. Run LAST: reloading a workbook with openxlsx
# scrambles embedded images, so charts are removed and re-added here after every other script has run.
suppressMessages(library(openxlsx))
wbf <- "Cancer_case_estimates.xlsx"; v <- "Outputs/cancer_viz/"
wb <- loadWorkbook(wbf)
for (n in c("Charts", "SHA_onc_charts", "Triangulation_charts")) if (n %in% names(wb)) removeWorksheet(wb, n)
add_charts <- function(sheet, title, files, h = 5.4, step = 30) {
  addWorksheet(wb, sheet); writeData(wb, sheet, title, startRow = 1); row <- 3
  for (f in files) { insertImage(wb, sheet, paste0(v, f), startRow = row, startCol = 1, width = 9.5, height = h, units = "in"); row <- row + step }
}
add_charts("Charts", "Triangulation charts (also saved as PNG in Outputs/cancer_viz/)",
  c("1_mortality_methods_vs_KNBS.png", "2_morbidity_methods_vs_KHIS.png", "3_all_methods_vs_GLOBOCAN.png", "4_prevalence_three_sources.png", "5_completeness_vs_recorded_deaths.png", "6_share_of_GLOBOCAN_by_source.png"))
add_charts("SHA_onc_charts", "SHA oncology claims charts (also saved in Outputs/cancer_viz/)",
  c("7_SHA_types_vs_GLOBOCAN.png", "8_SHA_five_cancers_vs_sources.png", "9_SHA_age_profile.png", "10_SHA_county_rates.png", "11_SHA_monthly_trend.png"), h = 5.2, step = 29)
add_charts("Triangulation_charts", "Triangulated cases: sources, types, tracker by year, KHIS aggregate, IHME (also saved in Outputs/cancer_viz/)",
  c("12_five_cancers_sources_triangulated.png", "13_top20_types_triangulated.png", "14_SHA_first_time_by_month.png", "15_tracker_all_cancers_by_year.png", "16_KHIS_aggregate_by_year.png", "17_IHME_vs_GLOBOCAN_prevalence.png"), h = 5.2, step = 29)
# keep Contents order: charts sheets sit after Seven_source_comparison
ord <- names(wb); keep <- c("Charts", "SHA_onc_charts", "Triangulation_charts"); pos <- match("SHA_onc_quality", ord)
neworder <- append(setdiff(ord, keep), keep, after = pos); worksheetOrder(wb) <- match(neworder, ord)
saveWorkbook(wb, wbf, overwrite = TRUE); cat("charts inserted:", paste(neworder[1:16], collapse = " | "), "\n")
