## Among patients who became LTFU (>90 days past a scheduled appointment), how many re-engaged?
## LTFU episode date = scheduled date + 90 days (year assigned from this date).
## Re-engaged = a later visit exists in the visits file (data end 2025-07-15).
library(data.table)
end_date <- as.IDate("2025-07-15")
v <- fread("CT_PatientVisits.csv", select = c("UniqueID", "VisitDate", "NextAppointmentDate"))
v <- v[!is.na(VisitDate), .(sched = max(NextAppointmentDate, na.rm = TRUE)), by = .(UniqueID, VisitDate)]
v[!is.finite(sched), sched := NA]
setorder(v, UniqueID, VisitDate)
v[, next_visit := shift(VisitDate, type = "lead"), by = UniqueID]
e <- v[!is.na(sched) & sched >= VisitDate & sched + 90 <= end_date &
         (is.na(next_visit) | next_visit > sched + 90)]
e[, `:=`(ltfu_date = sched + 90, returned = !is.na(next_visit),
         days_to_return = as.integer(next_visit - (sched + 90)))]
e[, year := year(ltfu_date)]
p <- unique(fread("CT_Patient.csv", select = c("UniqueID", "DOB")), by = "UniqueID")
e <- merge(e, p, by = "UniqueID", all.x = TRUE)
e[, age_group := fifelse(year - year(as.IDate(DOB)) < 15, "0-14", "15+")]
st <- fread("hiv_latest.csv", select = c("unique_id", "exit_reason"))
e <- merge(e, st, by.x = "UniqueID", by.y = "unique_id", all.x = TRUE)
summ <- function(d) d[, .(ltfu_episodes = .N, patients = uniqueN(UniqueID),
  re_engaged = sum(returned), pct_re_engaged = round(100 * mean(returned), 1),
  median_days_to_return = as.numeric(median(days_to_return, na.rm = TRUE)),
  not_returned_death = sum(!returned & exit_reason == "Death", na.rm = TRUE),
  not_returned_transfer = sum(!returned & exit_reason == "Transfer Out", na.rm = TRUE)), by = year][order(year)]
all <- summ(e); print(all)
age <- e[!is.na(age_group), .(episodes = .N, re_engaged = sum(returned),
  pct = round(100 * mean(returned), 1)), by = .(year, age_group)][order(year, age_group)]
print(dcast(age, year ~ age_group, value.var = c("episodes", "re_engaged", "pct")))
fwrite(all, "hiv_ltfu_then_reengaged_by_year.csv"); fwrite(age, "hiv_ltfu_then_reengaged_by_year_age.csv")

## ---- Fixed-window re-engagement (comparable across years) ----
## Only episodes with a full window of follow-up before the data end are included.
win <- function(w) {
  d <- e[ltfu_date + w <= end_date]
  d[, back := returned & days_to_return <= w]
  tot <- d[, .(episodes = .N, re_engaged = sum(back), pct = round(100 * mean(back), 1)), by = year]
  ag <- d[!is.na(age_group), .(pct = round(100 * mean(back), 1)), by = .(year, age_group)]
  ag <- dcast(ag, year ~ age_group, value.var = "pct", fun.aggregate = mean)
  setnames(ag, c("0-14", "15+"), c("pct_0_14", "pct_15plus"))
  out <- merge(tot, ag, by = "year")[order(year)]
  out[, window_days := w]; out
}
fixed <- rbindlist(lapply(c(90, 180, 365), win))
print(fixed)
fwrite(fixed, "hiv_ltfu_reengaged_fixed_windows_by_year.csv")
