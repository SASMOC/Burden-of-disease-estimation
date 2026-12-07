# =============================================================================
# R/23_hiv_on_art.R - people currently on ART by county (KHIS MOH 731)
# -----------------------------------------------------------------------------
# Used to share the national number of people living with HIV across counties.
# Source: PLWHIV-data.csv, KHIS facility-month extract of MOH 731 "currently on
# ART" by age and sex. The form changed in late 2024: the "MOH 731 On ART_..."
# elements (HV03-028 to 037) were replaced by "MOH 731_HIV_TB_OnART_..." (HV03-15
# to 28), which carry the same count. For each facility and month the larger of
# the two is taken, so a facility reporting on both forms is not counted twice.
# County value = monthly average over the chosen year (a stock, not a flow).
# Replaces the HIV EMR extract (HIV_data/county_hiv_burden.csv), which covers only
# 40 counties and about 33,000 patients and so cannot show where people with HIV live.
# Limitation: people are counted where they collect treatment, not where they live.
# =============================================================================
bod_hiv_on_art <- function(year, file = "PLWHIV-data.csv", min_months = 6) {
  library(data.table)
  if (!file.exists(file)) return(NULL)
  p <- fread(file, select = c("dataelementname", "period", "countyname", "mflcode", "value"))
  p <- p[grepl("^MOH 731 On ART|^MOH 731_HIV_TB_OnART", dataelementname) & period %/% 100 == year]
  if (!nrow(p)) return(NULL)
  p[, `:=`(value = as.numeric(value), form = fifelse(grepl("^MOH 731 On ART", dataelementname), "old", "new"))]
  f <- p[, .(v = sum(value, na.rm = TRUE)), by = .(countyname, mflcode, period, form)]
  f <- f[, .(on_art = max(v)), by = .(countyname, mflcode, period)]
  m <- f[, .(on_art = sum(on_art)), by = .(countyname, period)]
  out <- m[, .(on_art = mean(on_art), months = .N), by = countyname][months >= min_months]
  out[, ck := .ckey(sub("\\s*County$", "", countyname))]
  out[, .(ck, county = sub("\\s*County$", "", countyname), year = year, on_art = round(on_art), months)]
}
