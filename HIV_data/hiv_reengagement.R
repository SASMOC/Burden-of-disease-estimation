## Re-engagement in care by year, from CT_PatientVisits.csv
## Interruption: next visit occurs > 28 days after the scheduled NextAppointmentDate of the prior visit
## Re-engagement: the return visit that ends an interruption; counted in year of return.
## LTFU-level interruption: > 90 days late. Age (0-14 / 15+) at return from dob_clean.
library(data.table)
v <- fread("CT_PatientVisits.csv", select = c("UniqueID","VisitDate","NextAppointmentDate"))
v <- v[!is.na(VisitDate), .(NextAppointmentDate = max(NextAppointmentDate, na.rm = TRUE)), by = .(UniqueID, VisitDate)]
v[!is.finite(NextAppointmentDate), NextAppointmentDate := NA]
setorder(v, UniqueID, VisitDate)
v[, `:=`(prev_sched = shift(NextAppointmentDate), prev_visit = shift(VisitDate)), by = UniqueID]
r <- v[!is.na(prev_sched) & prev_sched >= prev_visit & prev_sched <= VisitDate]  # plausible schedules only
r[, days_late := as.integer(VisitDate - prev_sched)]
r <- r[days_late > 28]
r[, `:=`(year = year(VisitDate), ltfu90 = days_late > 90)]
h <- unique(fread("CT_Patient.csv", select = c("UniqueID","DOB")), by = "UniqueID")
setnames(h, c("unique_id","dob_clean")); h[, dob_clean := as.IDate(dob_clean)]
r <- merge(r, h, by.x = "UniqueID", by.y = "unique_id", all.x = TRUE)
r[, age := year - year(as.Date(dob_clean))]
r[, age_group := fifelse(is.na(age), NA_character_, fifelse(age < 15, "0-14", "15+"))]
tot <- v[, .(visits_in_year = .N, patients_in_care = uniqueN(UniqueID)), by = .(year = year(VisitDate))]
a <- r[, .(returns_after_28d_late = .N, patients = uniqueN(UniqueID),
           returns_after_90d_late = sum(ltfu90), median_days_late = as.numeric(median(days_late))), by = year]
b <- r[!is.na(age_group), .(n28 = .N, n90 = sum(ltfu90)), by = .(year, age_group)]
out <- merge(merge(tot, a, by = "year"), dcast(b, year ~ age_group, value.var = c("n28","n90")), by = "year")
out[, pct_of_patients_in_care := round(100 * patients / patients_in_care, 1)]
out <- out[order(year)]
print(out)
fwrite(out, "hiv_reengagement_by_year.csv")
