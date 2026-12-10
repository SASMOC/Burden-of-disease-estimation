# =============================================================================
# 26_align_methods.R - triangulated cases and deaths carried into the methods
# -----------------------------------------------------------------------------
# Wherever triangulation changed a condition in a county,
#   cases  : SHA claims, utilisation, KHIS aggregates, programme registers,
#            TB, HIV and national figures
#   deaths : the vital statistics reports (registered deaths by cause, adjusted
#            for registration completeness) and registered deaths by county
# the adjusted methods (M1, M2, M3, M1b, M5, Consensus) show the Triangulated
# figure. YLL goes with deaths, YLD with cases, DALYs = YLD + YLL.
# Unadjusted stays as recorded.
# Bayesian: conditions with a fitted model are fitted ON the adjusted cases and
# deaths (R/10, bod_adjust_cases) and keep the model's estimates; the figure is
# only filled in where the model gives none. Conditions without a model are
# treated like the other adjusted methods.
# Where no other source adds anything, each method keeps its own estimate.
# =============================================================================

# one row per condition x county. cases / deaths are NA where that side did not change.
# est = Triangulated, cons = Consensus before alignment
bod_programme_pairs <- function(est, cons, programme, anchors, floors, cond_node) {
  library(data.table)
  conds_of <- function(node) unique(cond_node$cond[cond_node$node == node])
  set <- unlist(lapply(programme, function(p) {
    x <- conds_of(p$node); for (e in p$exclude) x <- x[!startsWith(x, e)]; x }))
  set <- unique(c(set, unlist(lapply(anchors, function(a) conds_of(a$node)))))
  pairs <- est[cond %in% set, .(cond, ck)]
  all_conds <- unique(c(est$cond, cond_node$cond))
  for (fl in floors) {
    conds <- all_conds[Reduce(`|`, lapply(fl$codes, function(p) startsWith(all_conds, p)))]
    if (!length(conds)) next
    now <- cons[cond %in% conds, .(n = sum(cases, na.rm = TRUE)), by = ck]
    v <- data.table(ck = names(fl$value), v = as.numeric(fl$value))
    up <- v$ck[v$v > fcoalesce(now$n[match(v$ck, now$ck)], 0) + 0.5]
    pairs <- rbind(pairs, est[cond %in% conds & ck %in% up, .(cond, ck)])
  }
  # every other pair where claims, utilisation or another source moved the count
  moved <- merge(est[, .(cond, ck, t = cases, td = deaths)], cons[, .(cond, ck, n = cases, nd = deaths)], by = c("cond", "ck"), all.x = TRUE)
  cpairs <- unique(rbind(pairs, moved[abs(fcoalesce(t, 0) - fcoalesce(n, 0)) > 0.5, .(cond, ck)]))
  dpairs <- moved[abs(fcoalesce(td, 0) - fcoalesce(nd, 0)) > 1e-6, .(cond, ck)]
  cp <- merge(cpairs, est[, .(cond, ck, cases, cases_lo, cases_hi)], by = c("cond", "ck"))
  dp <- merge(dpairs, est[, .(cond, ck, deaths = fcoalesce(deaths, 0), yll = fcoalesce(yll, 0))], by = c("cond", "ck"))
  merge(cp, dp, by = c("cond", "ck"), all = TRUE)
}

# condition x county table (E): put the triangulated figures into the adjusted methods
bod_align_county <- function(E, pairs, dw) {
  library(data.table)
  methods <- setdiff(unique(E$method), c("Triangulated", "Unadjusted"))
  grid <- pairs[, .(method = methods), by = .(cond, ck, t = cases, td = deaths, ty = yll, tlo = cases_lo, thi = cases_hi)]
  fitted <- unique(E$cond[E$bayes_modelled %in% TRUE])
  new <- grid[!E, on = c("cond", "ck", "method")][fcoalesce(t, 0) > 0 | fcoalesce(td, 0) > 0, .(cond, ck, method, cases = 0, deaths = 0, yll = 0)]
  new <- new[!(method == "Bayesian" & cond %in% fitted)]           # no model estimate is invented
  if (nrow(new)) {
    E <- rbindlist(list(E, new), use.names = TRUE, fill = TRUE)
    E[, bayes_modelled := cond %in% fitted]
  }
  i <- grid[E, on = c("cond", "ck", "method"), which = FALSE]       # one row of grid values per row of E
  model <- E$method == "Bayesian" & E$cond %in% fitted
  hc <- which(!is.na(i$t) & !model)
  hd <- which(!is.na(i$td) & (!model | is.na(E$deaths)))
  w <- unname(dw[E$cond])
  set(E, hc, "cases", i$t[hc]); set(E, hc, "yld", i$t[hc] * w[hc])
  set(E, hd, "deaths", i$td[hd]); set(E, hd, "yll", i$ty[hd])
  both <- union(hc, hd)
  set(E, both, "dalys", E$yld[both] + E$yll[both])
  main <- E$method %in% c("Consensus", "Bayesian", "M1_Facility")
  for (s in c("lo", "hi")) {
    if (!paste0("cases_", s) %in% names(E)) next
    has <- hc[main[hc]]
    v <- i[[paste0("t", s)]][has]
    set(E, has, paste0("cases_", s), v); set(E, has, paste0("yld_", s), v * w[has])
    has_d <- hd[main[hd]]
    set(E, has_d, paste0("deaths_", s), i$td[has_d]); set(E, has_d, paste0("yll_", s), i$ty[has_d])
    has <- union(has, has_d)
    set(E, has, paste0("dalys_", s), E[[paste0("yld_", s)]][has] + E[[paste0("yll_", s)]][has])
  }
  E[]
}

# condition x county x year series (with or without a method column). Case figures are an
# average per year, so they are the same in every year; deaths keep the year-to-year pattern
# of the series, scaled so that the yearly average equals the triangulated figure.
bod_align_years <- function(x, pairs, years, dw) {
  library(data.table)
  x <- as.data.table(x)
  by_m <- "method" %in% names(x)
  keys <- c("cond", "ck", "Year", if (by_m) "method")
  grid <- pairs[, .(Year = years), by = .(cond, ck, t = cases, td = deaths, ty = yll)]
  if (by_m) grid <- grid[, .(method = setdiff(unique(x$method), c("Unadjusted", "Bayesian"))), by = .(cond, ck, Year, t, td, ty)]
  out <- merge(x, grid, by = keys, all = TRUE)
  for (v in c("cases", "deaths", "yll")) set(out, which(is.na(out[[v]])), v, 0)
  hc <- which(!is.na(out$t))
  set(out, hc, "cases", out$t[hc])
  if ("yld" %in% names(out)) set(out, hc, "yld", out$t[hc] * unname(dw[out$cond[hc]]))
  groups <- c("cond", "ck", if (by_m) "method")
  for (v in c("deaths", "yll")) {
    target <- if (v == "deaths") "td" else "ty"
    out[, m := sum(.SD[[1]]) / length(years), by = groups, .SDcols = v]
    h <- which(!is.na(out[[target]]))
    set(out, h, v, fifelse(out$m[h] > 0, out[[v]][h] * out[[target]][h] / out$m[h], out[[target]][h]))
  }
  if ("county" %in% names(out)) out[is.na(county), county := x$county[match(ck, x$ck)]]
  out[, c("t", "td", "ty", "m") := NULL]
  out[]
}

# detailed cells (county x year x age x sex x condition): each adjusted method takes the
# Triangulated cells for the side (cases, or deaths and YLL) that triangulation changed
bod_align_detail <- function(d, pairs) {
  library(data.table)
  keys <- c("county", "Year", "age_group", "gender", "cond")
  case_key <- pairs[!is.na(cases), paste(cond, ck)]
  death_key <- pairs[!is.na(deaths), paste(cond, ck)]
  d <- copy(d)[, ck := .ckey(county)]
  d[, hit := paste(cond, ck) %chin% c(case_key, death_key)]
  tri <- d[method == "Triangulated" & hit == TRUE, c(keys, "records", "cases", "deaths", "yll"), with = FALSE]
  setnames(tri, c("records", "cases", "deaths", "yll"), c("t_records", "t_cases", "t_deaths", "t_yll"))
  keep <- c("Triangulated", "Unadjusted", "Bayesian")
  rest <- d[hit == FALSE | method %in% keep][, c("ck", "hit") := NULL]
  fixed <- lapply(setdiff(unique(d$method), keep), function(m) {
    x <- merge(d[method == m & hit == TRUE][, c("ck", "hit", "method") := NULL], tri, by = keys, all = TRUE)
    k <- paste(x$cond, .ckey(x$county)); hc <- k %chin% case_key; hd <- k %chin% death_key
    x[, `:=`(records = pmax(fcoalesce(as.numeric(records), 0), fcoalesce(as.numeric(t_records), 0)),
             cases = fifelse(hc, fcoalesce(t_cases, 0), fcoalesce(cases, 0)),
             deaths = fifelse(hd, fcoalesce(t_deaths, 0), fcoalesce(deaths, 0)),
             yll = fifelse(hd, fcoalesce(t_yll, 0), fcoalesce(yll, 0)), method = m)]
    x[, c("t_records", "t_cases", "t_deaths", "t_yll") := NULL]
    x
  })
  rbindlist(c(list(rest), fixed), use.names = TRUE, fill = TRUE)
}

# which source changed each condition, for the "Triangulated (...)" label:
# sc = cases, sd = deaths, as one " + " separated string per condition
bod_source_tags <- function(log, pairs, programme, anchors, floors, cond_node) {
  library(data.table)
  conds_of <- function(node) unique(cond_node$cond[cond_node$node == node])
  all_conds <- unique(c(pairs$cond, cond_node$cond))
  claims <- unique(c(log[level == "condition x county", id], log[level == "condition" & source == "SHA claims", id]))
  base <- rbind(data.table(cond = claims, tag = rep("SHA claims", length(claims))),
                data.table(cond = log[level == "condition" & source == "Utilisation", id])[, tag := "SHA utilisation"])
  set <- rbindlist(c(
    lapply(programme, function(p) { x <- conds_of(p$node); for (e in p$exclude) x <- x[!startsWith(x, e)]
      data.table(cond = x)[, tag := if (grepl("TB|TIBU", p$source)) "Programme data (TB register)" else "KHIS aggregate"] }),
    lapply(anchors, function(a) data.table(cond = conds_of(a$node))[, tag := "Programme data (national figure)"])))
  fl <- rbindlist(lapply(floors, function(f) {
    x <- all_conds[Reduce(`|`, lapply(f$codes, function(p) startsWith(all_conds, p)))]
    data.table(cond = x)[, tag := if (grepl("SHA claims", f$source)) "SHA claims" else "KHIS aggregate"] }))
  if (nrow(set)) base <- base[!cond %in% set$cond]          # a set figure replaces claims and utilisation
  tags <- unique(rbind(base, set, fl))[cond %in% pairs$cond[!is.na(pairs$cases)]]
  sc <- tags[order(tag), .(sc = paste(tag, collapse = " + ")), by = cond]
  merge(sc, data.table(cond = unique(pairs$cond[!is.na(pairs$deaths)]))[, sd := "KNBS vital statistics"], by = "cond", all = TRUE)
}
