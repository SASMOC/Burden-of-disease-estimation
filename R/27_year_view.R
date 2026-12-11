# =============================================================================
# 27_year_view.R - single-year figures for the dashboard's Year selector
# -----------------------------------------------------------------------------
# Builds dashboard/years/y<year>.js from the detailed table (county x year) with
# the same cause roll-up as dashboard/index.html. Cases that a programme count
# sets (asthma, diabetes, hypertension, epilepsy, malaria, TB) follow that
# year's own KHIS figure in the methods that carry the triangulated figure.
# SHA claims, utilisation and national figures are one figure for all years:
# for a single year they are held at the same rate and applied to that year's
# KNBS projected population (the four-year average is unchanged).
# Run after a rebuild: Rscript R/27_year_view.R
# =============================================================================
suppressMessages({library(data.table); library(dplyr)})
key <- function(x) sub("^nairobicity$", "nairobi", gsub("[^a-z]", "", tolower(sub(" County$", "", x))))
V <- c("cases", "deaths", "yll", "yld", "dalys")

l <- readLines("dashboard/index.html", warn = FALSE)
D <- jsonlite::fromJSON(sub(";$", "", sub("^const D = ", "", l[grep("^const D = ", l)])), simplifyVector = FALSE)
rm(l)
M <- unlist(D$meta$methods)
CK <- vapply(D$counties, function(c) key(c$name), "")
nodes <- rbindlist(lapply(D$nodes, function(n) data.table(id = n$id, name = n$name, parent = if (is.null(n$parent)) NA_character_ else n$parent)))
CO <- rbindlist(lapply(D$cond, function(c) data.table(cond = tolower(c$code), code = c$code, unit = c$unit,
  dw = if (is.numeric(c$dw)) c$dw else NA_real_, other = !is.null(c$sc), big = !is.null(c$km) || isTRUE(c$big))))
up <- function(u) { out <- "ALL"; while (!is.na(u) && u %in% nodes$id) { out <- c(out, u); u <- nodes$parent[match(u, nodes$id)] }; unique(out) }
cn <- rbindlist(lapply(unique(CO$unit), function(u) data.table(unit = u, node = up(u))))
cn <- merge(CO[, .(cond, unit)], cn, by = "unit", allow.cartesian = TRUE)

# detailed table summed to method x county x year x condition (Bayesian: its own file,
# classical consensus where a condition has no fitted model)
sum_up <- function(path, bayes = FALSE) {
  q <- arrow::open_dataset(path)
  q <- if (bayes) group_by(q, county, year, icd11_code) else group_by(q, method, county, year, icd11_code)
  x <- as.data.table(collect(summarise(q, cases = sum(cases, na.rm = TRUE), deaths = sum(deaths, na.rm = TRUE), yll = sum(yll, na.rm = TRUE),
                                       yld = sum(yld, na.rm = TRUE), dalys = sum(dalys, na.rm = TRUE), .groups = "drop")))
  setnames(x, c("year", "icd11_code"), c("Year", "cond"))
  if (bayes) x[, method := "Bayesian"]
  x[, `:=`(ck = key(county), cond = tolower(cond), county = NULL)][]
}
X <- sum_up("Outputs/bod_detail_county_year_age_sex.parquet")
B <- sum_up("Outputs/bod_detail_bayes_county_year_ageband.parquet", bayes = TRUE)
years <- sort(unique(X$Year))
rest <- X[method %in% c("M1_Facility", "M2_Catchment", "M3_BedCapacity", "M1b_Level4_6") & !cond %in% B$cond,
          lapply(.SD, median), by = .(ck, Year, cond), .SDcols = V][, method := "Bayesian"]
X <- rbindlist(list(X[method != "Bayesian"], B, rest), use.names = TRUE)
fitted <- unique(B$cond); rm(B, rest); invisible(gc())

# ---- year factors for the counts that programme data set ----------------------
source("R/16_programme_sources.R")
prog_year <- function(y) {                                   # node name -> county values in the years y
  s <- bod_programme_sources(y, key, function(n) n)
  tb <- fread("TB_data_khis aggregate.csv")
  col <- grep("^TCP-1 Number of notified cases of all forms", names(tb), value = TRUE)[1]
  tb <- tb[periodid %in% y, .(v = mean(as.numeric(gsub(",", "", as.character(get(col)))), na.rm = TRUE)), by = .(ck = key(organisationunitname))]
  s[["Tuberculosis"]] <- list(node = "Tuberculosis", value = as.list(setNames(tb$v, tb$ck)), exclude = character(0))
  s
}
all_years <- prog_year(years)
confirmed <- fread("config/asthma_khis_national.csv")        # national asthma totals confirmed by the project team
fac <- rbindlist(lapply(years, function(y) {
  one <- prog_year(y)
  rbindlist(lapply(names(one), function(nm) {
    v <- unlist(one[[nm]]$value); a <- unlist(all_years[[nm]]$value)
    if (nm == "Asthma" && y %in% confirmed$year) v <- v * confirmed$diagnoses[confirmed$year == y] / sum(v)
    ids <- nodes$id[nodes$name == nm]; conds <- unique(cn$cond[cn$node %in% ids])
    for (p in one[[nm]]$exclude) conds <- conds[!startsWith(conds, p)]
    ck <- intersect(names(v), names(a)); ck <- ck[is.finite(v[ck] / a[ck]) & a[ck] > 0 & v[ck] > 0]
    CJ(cond = conds, ck = ck)[, `:=`(Year = y, f = v[ck] / a[ck])]
  }))
}))
X <- merge(X, fac, by = c("cond", "ck", "Year"), all.x = TRUE)
hit <- which(!is.na(X$f) & X$method != "Unadjusted" & !(X$method == "Bayesian" & X$cond %in% fitted))
X[, avg := sum(cases) / length(years), by = .(method, ck, cond)]       # a set figure is the year's report, not the tracker's year pattern
set(X, hit, "cases", X$avg[hit] * X$f[hit]); X[, avg := NULL]
w <- CO$dw[match(X$cond[hit], CO$cond)]
set(X, hit, "yld", X$cases[hit] * w); set(X, hit, "dalys", fcoalesce(X$cases[hit] * w, 0) + X$yll[hit])
# other conditions with a one-figure source: the level grows with the county's population
P <- fread("config/knbs_population_projection.csv")[year %in% years, .(p = sum(as.numeric(population))), by = .(ck = key(ck), Year = year)]
P[, g := p / mean(p) - 1, by = ck]
X[, g := P$g[match(paste(X$ck, X$Year), paste(P$ck, P$Year))]]
pop_hit <- setdiff(which(X$cond %in% CO$cond[CO$other] & X$method != "Unadjusted" & !(X$method == "Bayesian" & X$cond %in% fitted) & !is.na(X$g)), hit)
X[, avg := sum(cases) / length(years), by = .(method, ck, cond)]
set(X, pop_hit, "cases", pmax(0, X$cases[pop_hit] + X$avg[pop_hit] * X$g[pop_hit])); X[, c("avg", "g") := NULL]
w <- CO$dw[match(X$cond[pop_hit], CO$cond)]
set(X, pop_hit, "yld", X$cases[pop_hit] * w); set(X, pop_hit, "dalys", fcoalesce(X$cases[pop_hit] * w, 0) + X$yll[pop_hit])
cat("conditions following population:", uniqueN(X$cond[pop_hit]), "| set by a yearly programme report:", uniqueN(X$cond[hit]), "\n")
X[, f := NULL]
X[cond %in% CO$cond[is.na(CO$dw)], yld := NA_real_]

# ---- one file per year, in the shapes the dashboard already uses ---------------
F5 <- c(cases = "c", deaths = "d", yll = "y", yld = "l", dalys = "a")
num <- function(v) { v <- round(v, 1); v[!is.finite(v)] <- NA; v }
dir.create("dashboard/years", showWarnings = FALSE)
big <- CO$cond[CO$big]
for (y in years) {
  x <- X[Year == y]
  R <- merge(x, cn[, .(cond, node)], by = "cond", allow.cartesian = TRUE)[, lapply(.SD, function(v) sum(v, na.rm = TRUE)), by = .(node, method, ck), .SDcols = V]
  est <- lapply(split(R, R$node), function(s) lapply(split(s, s$method), function(m) {
    i <- match(CK, m$ck); setNames(lapply(V, function(v) num(m[[v]][i])), F5[V]) }))
  nat <- x[, lapply(.SD, function(v) if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE)), by = .(cond, method), .SDcols = V]
  nat_s <- split(nat, by = "cond"); cty_s <- split(x[cond %in% big], by = "cond")
  k <- "Consensus"
  cj <- setNames(lapply(seq_len(nrow(CO)), function(i) {
    cd <- CO$cond[i]; n <- nat_s[[cd]]
    j <- if (is.null(n)) rep(NA_integer_, length(M)) else match(M, n$method)
    mat <- lapply(V, function(v) if (is.null(n)) rep(0, length(M)) else num(n[[v]][j]))
    if (is.na(CO$dw[i])) mat[[5]] <- rep(NA_real_, length(M))   # no disability weight: no DALYs for the condition, as in the all-years view
    o <- list(c = mat[[1]], d = mat[[2]][match(k, M)], a = mat[[5]][match(k, M)], m = mat)
    if (CO$big[i]) { s <- cty_s[[cd]]
      o$km <- lapply(M, function(md) { if (is.null(s)) return(NULL); z <- s[method == md]; if (!nrow(z)) return(NULL); z <- z[match(CK, z$ck)]; lapply(V, function(v) if (v == "dalys" && is.na(CO$dw[i])) rep(NA_real_, length(CK)) else num(z[[v]])) }) }
    o
  }), CO$code)
  js <- jsonlite::toJSON(list(est = est, cond = cj), auto_unbox = TRUE, na = "null", null = "null")
  writeLines(paste0("window.YEARS=window.YEARS||{};window.YEARS[", y, "]=", js, ";"), sprintf("dashboard/years/y%d.js", y), useBytes = TRUE)
  t <- nat[method == "Triangulated"]
  cat(y, "| Triangulated cases", format(round(sum(t$cases)), big.mark = ","), "deaths", format(round(sum(t$deaths)), big.mark = ","),
      "| asthma", format(round(t[cond == "ca23", sum(cases)]), big.mark = ","), "\n")
}
