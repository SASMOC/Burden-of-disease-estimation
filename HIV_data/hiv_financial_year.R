## Suppression estimate by FINANCIAL YEAR (1 Jul - 30 Jun), assuming everyone is on DTG.
## Cohort FY Y: patients with an ARV dispense in FY Y. Retained = any dispense in FY Y+1.
## Suppression (all started on ART) ~ retained % x assumed suppression among tested. NOT observed VL.
library(data.table); library(openxlsx)
fy_num <- function(d) fifelse(month(d) >= 7, year(d), year(d) - 1L)
ph <- fread("CT_PatientPharmacy.csv", select = c("UniqueID", "DispenseDate", "TreatmentType", "Drug"))
ph <- ph[TreatmentType == "ARV" & !is.na(DispenseDate) & !is.na(Drug) & Drug != ""]
ph[, `:=`(dtg = grepl("DTG|TLD|DOLUT", Drug, ignore.case = TRUE), fyn = fy_num(DispenseDate))]
setorder(ph, UniqueID, DispenseDate)
act  <- unique(ph[, .(UniqueID, fyn)])
last <- ph[, .SD[.N], by = .(UniqueID, fyn)][, .(UniqueID, fyn, dtg)]
st <- fread("CT_PatientStatus.csv", select = c("UniqueID", "ExitDate", "ExitReason"))
st <- st[, .SD[which.max(ExitDate)], by = UniqueID]
cohorts <- rbindlist(lapply(2021:2023, function(y) {
  c0 <- merge(last[fyn == y], st, by = "UniqueID", all.x = TRUE)
  c0[, ret := UniqueID %in% act[fyn == y + 1, UniqueID]]
  exfy <- fy_num(as.IDate(c0$ExitDate))
  c0[, `:=`(died = !ret & !is.na(exfy) & exfy %in% c(y, y + 1) & toupper(ExitReason) %in% "DEATH",
            transferred = !ret & !is.na(exfy) & exfy %in% c(y, y + 1) & grepl("TRANSFER", toupper(ExitReason)))]
  c0[, cohort_fy := sprintf("FY%d/%s", y, substr(y + 1, 3, 4))]
  c0
}))
mk <- function(d, label) d[, .(patients = .N, retained_pct = round(100 * mean(ret), 1),
  died_pct = round(100 * mean(died), 1), transferred_out_pct = round(100 * mean(transferred), 1)), by = cohort_fy][, group := label][]
ret <- rbind(mk(cohorts[dtg == TRUE], "DTG-based"), mk(cohorts, "All ART (DTG assumed for all)"))
setcolorder(ret, c("group", "cohort_fy")); ret <- ret[order(group, cohort_fy)]
sc <- rbindlist(lapply(c(90, 93, 95), function(s) copy(ret)[, `:=`(assumed_suppression_among_tested_pct = s,
  est_suppressed_of_all_started_pct = round(retained_pct * s / 100, 1),
  est_incl_transfers_out_pct = round((retained_pct + transferred_out_pct) * s / 100, 1))]))
sc <- sc[order(group, cohort_fy, assumed_suppression_among_tested_pct)]
print(ret); print(sc[group == "All ART (DTG assumed for all)"])

wb <- loadWorkbook("HIV_analysis_summary_all.xlsx")
hs <- createStyle(textDecoration = "bold", fgFill = "#DCE6F1", border = "bottom")
nm <- "8_FY_Suppression_estimate"; if (nm %in% names(wb)) removeWorksheet(wb, nm); addWorksheet(wb, nm)
writeData(wb, nm, data.frame(Note = c(
  "ESTIMATE, not observed viral load (no VL results in the data). Financial year = 1 Jul to 30 Jun.",
  "Cohort FY = patients with an ARV dispense in that FY; retained = any dispense in the next FY. FY2024/25 onward has no complete next FY in the data (ends 2025-07-15).",
  "Estimated suppression of all started on ART = retained % x assumed suppression among those tested (90/93/95% are assumptions). Last column adds patients transferred out, assumed still on ART elsewhere.")), headerStyle = hs)
writeData(wb, nm, ret, startRow = 6, headerStyle = hs)
writeData(wb, nm, sc, startRow = 6 + nrow(ret) + 3, headerStyle = hs)
setColWidths(wb, nm, cols = 1:8, widths = "auto"); setColWidths(wb, nm, cols = 1, widths = 32)
saveWorkbook(wb, "HIV_analysis_summary_all.xlsx", overwrite = TRUE)
cat("Saved sheet", nm, "\n")
