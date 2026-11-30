## DTG vs non-DTG ART: treatment-outcome PROXIES (no viral load data available)
## Cohort year Y (2021-2023): patients with an ARV dispense in Y; regimen = last dispense in Y.
## Outcomes over the following calendar year (Y+1): retained (any dispense), died, transferred out,
## no further record (LTFU/unknown); plus EAC referral in Y..Y+1 (EAC follows a high viral load,
## so it is a proxy for virological failure, NOT a suppression rate).
library(data.table)
ph <- fread("CT_PatientPharmacy.csv", select = c("UniqueID","DispenseDate","TreatmentType","Drug"))
ph <- ph[TreatmentType == "ARV" & !is.na(DispenseDate) & !is.na(Drug) & Drug != ""]
ph[, dtg := grepl("DTG|TLD|DOLUT", Drug, ignore.case = TRUE)]
ph[, year := year(DispenseDate)]
act <- ph[, .(any_disp = TRUE), by = .(UniqueID, year)]
setorder(ph, UniqueID, DispenseDate)
last <- ph[, .SD[.N], by = .(UniqueID, year)][, .(UniqueID, year, dtg, last_disp = DispenseDate)]
st <- fread("CT_PatientStatus.csv", select = c("UniqueID","ExitDate","ExitReason"))
st <- st[, .SD[which.max(ExitDate)], by = UniqueID]
eac <- unique(fread("CT_EnhancedAdherenceCounselling.csv", select = c("UniqueID","VisitDate"))[, .(UniqueID, eyear = year(VisitDate))])
pt <- unique(fread("CT_Patient.csv", select = c("UniqueID","DOB")), by = "UniqueID")
res <- rbindlist(lapply(2021:2023, function(y) {
  c0 <- last[year == y]
  c0 <- merge(c0, st, by = "UniqueID", all.x = TRUE)
  c0[, ret := UniqueID %in% act[year == y + 1, UniqueID]]
  c0[, exit_yr := year(as.IDate(ExitDate))]
  ex <- !is.na(c0$exit_yr) & c0$exit_yr %in% c(y, y + 1)
  c0[, outcome := fcase(ret, "Retained",
                        ex & toupper(ExitReason) == "DEATH", "Died",
                        ex & grepl("TRANSFER", toupper(ExitReason)), "Transferred out",
                        default = "No further record (LTFU/unknown)")]
  c0[, eac := UniqueID %in% eac[eyear %in% c(y, y + 1), UniqueID]]
  c0 <- merge(c0, pt, by = "UniqueID", all.x = TRUE)
  c0[, age_group := fifelse(y - year(as.IDate(DOB)) < 15, "0-14", "15+")]
  c0[, regimen := fifelse(dtg, "DTG-based", "Non-DTG")]
  c0[, cohort_year := y]; c0
}))
sm <- function(d, ...) d[, .(patients = .N,
  retained = round(100 * mean(outcome == "Retained"), 1), died = round(100 * mean(outcome == "Died"), 1),
  transferred_out = round(100 * mean(outcome == "Transferred out"), 1),
  no_further_record = round(100 * mean(grepl("^No further", outcome)), 1),
  eac_referral = round(100 * mean(eac), 1)), by = c("cohort_year", "regimen", ...)][order(cohort_year, regimen)]
a <- sm(res); print(a)
b <- sm(res[!is.na(age_group)], "age_group"); print(b)
fwrite(a, "hiv_dtg_proxy_outcomes_by_year.csv"); fwrite(b, "hiv_dtg_proxy_outcomes_by_year_age.csv")

## EAC referral by outcome (is EAC concentrated in the retained, or in LTFU/deaths?)
e <- res[, .(patients = .N, eac_n = sum(eac), eac_pct = round(100 * mean(eac), 1)),
         by = .(cohort_year, regimen, outcome)][order(cohort_year, regimen, outcome)]
print(e); fwrite(e, "hiv_dtg_proxy_eac_by_outcome.csv")
