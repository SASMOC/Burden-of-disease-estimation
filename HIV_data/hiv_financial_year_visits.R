## Suppression ESTIMATE by financial year (1 Jul - 30 Jun) using ALL patients seen in care (visits file)
## Cohort FY Y: patients with a visit in FY Y.  Retained = any visit in FY Y+1.
## Died / transferred out from CT_PatientStatus (exit in FY Y or Y+1, no visit in FY Y+1).
## Suppression of all in care ~ retained % x assumed suppression among tested (assumption, not observed VL).
## DTG status (from pharmacy, where recorded) is shown as a secondary breakdown only.
library(data.table); library(openxlsx)
fy_num <- function(d) fifelse(month(d) >= 7, year(d), year(d) - 1L)
v <- fread("CT_PatientVisits.csv", select = c("UniqueID", "VisitDate"))
v <- unique(v[!is.na(VisitDate), .(UniqueID, fyn = fy_num(VisitDate))])
cat("Unique patients per FY (visits):\n"); print(v[, .N, by = fyn][order(fyn)])

ph <- fread("CT_PatientPharmacy.csv", select = c("UniqueID", "DispenseDate", "TreatmentType", "Drug"))
ph <- ph[TreatmentType == "ARV" & !is.na(DispenseDate) & !is.na(Drug) & Drug != ""]
ph[, `:=`(dtg = grepl("DTG|TLD|DOLUT", Drug, ignore.case = TRUE), fyn = fy_num(DispenseDate))]
setorder(ph, UniqueID, DispenseDate)
dtg_status <- ph[, .SD[.N], by = .(UniqueID, fyn)][, .(UniqueID, fyn, dtg)]
rm(ph)

st <- fread("CT_PatientStatus.csv", select = c("UniqueID", "ExitDate", "ExitReason"))
st <- st[, .SD[which.max(ExitDate)], by = UniqueID]

cohorts <- rbindlist(lapply(2021:2023, function(y) {
  c0 <- merge(v[fyn == y], st, by = "UniqueID", all.x = TRUE)
  c0[, ret := UniqueID %in% v[fyn == y + 1, UniqueID]]
  exfy <- fy_num(as.IDate(c0$ExitDate)); inwin <- !is.na(exfy) & exfy %in% c(y, y + 1)
  c0[, `:=`(died = !ret & inwin & toupper(ExitReason) %in% "DEATH",
            transferred = !ret & inwin & grepl("TRANSFER", toupper(ExitReason)))]
  c0 <- merge(c0, dtg_status[fyn == y, .(UniqueID, dtg)], by = "UniqueID", all.x = TRUE)
  c0[, dtg_group := fcase(dtg %in% TRUE, "DTG-based (pharmacy)", dtg %in% FALSE, "Non-DTG (pharmacy)",
                          default = "No pharmacy record")]
  c0[, cohort_fy := sprintf("FY%d/%s", y, substr(y + 1, 3, 4))]
  c0[, .(UniqueID, cohort_fy, ret, died, transferred, dtg_group)]
}))
mk <- function(d, label) d[, .(patients = .N, retained_pct = round(100 * mean(ret), 1),
  died_pct = round(100 * mean(died), 1), transferred_out_pct = round(100 * mean(transferred), 1)),
  by = cohort_fy][, group := label][]
ret <- rbind(mk(cohorts, "All patients seen in care"),
             rbindlist(lapply(unique(cohorts$dtg_group), function(g) mk(cohorts[dtg_group == g], g))))
setcolorder(ret, c("group", "cohort_fy")); ret <- ret[order(group, cohort_fy)]
sc <- rbindlist(lapply(c(90, 93, 95), function(s) copy(ret)[, `:=`(assumed_suppression_among_tested_pct = s,
  est_suppressed_of_all_in_care_pct = round(retained_pct * s / 100, 1),
  est_incl_transfers_out_pct = round((retained_pct + transferred_out_pct) * s / 100, 1))]))
sc <- sc[group == "All patients seen in care"][order(cohort_fy, assumed_suppression_among_tested_pct)]
print(ret); print(sc)

wb <- loadWorkbook("HIV_analysis_summary_all.xlsx")
hs <- createStyle(textDecoration = "bold", fgFill = "#DCE6F1", border = "bottom")
nm <- "8_FY_Suppression_estimate"; if (nm %in% names(wb)) removeWorksheet(wb, nm); addWorksheet(wb, nm)
writeData(wb, nm, data.frame(Note = c(
  "ESTIMATE, not observed viral load (no VL results in the data). Financial year = 1 Jul to 30 Jun. Everyone is assumed to be on DTG.",
  "Cohort FY = unique patients with a visit in that FY (visits file, about 1.3-1.4M); retained = any visit in the next FY. FY2024/25 onward has no complete next FY (data end 2025-07-15).",
  "Estimated suppression of all in care = retained % x assumed suppression among those tested (90/93/95% are assumptions). Last column adds patients transferred out, assumed still on ART elsewhere.",
  "Rows by pharmacy group show retention by DTG status where a dispense with a drug name exists; patients without a pharmacy record cannot be classified.")), headerStyle = hs)
writeData(wb, nm, ret, startRow = 7, headerStyle = hs)
writeData(wb, nm, sc, startRow = 7 + nrow(ret) + 3, headerStyle = hs)
setColWidths(wb, nm, cols = 1:8, widths = "auto"); setColWidths(wb, nm, cols = 1, widths = 32)
saveWorkbook(wb, "HIV_analysis_summary_all.xlsx", overwrite = TRUE)
cat("Saved sheet", nm, "\n")
