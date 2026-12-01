# =============================================================================
# 14_triangulate_floor.R - the "Triangulated" figure
# -----------------------------------------------------------------------------
# Rule: keep the Consensus estimate where it is the higher value; where another
# source is higher, raise the estimate to that source. It is never below
# Consensus. Sources, applied in this order:
#   cases  : (a1) per condition and county - SHA claims distinct patients, by
#                county of treating facility (as observed, NOT scaled to a year)
#            (a2) per condition, national - utilisation unique patients (12 months,
#                lower bound; no county split) and the SHA claims national count
#                (which includes patients with no county)
#            (b) per county - TB notifications (Tuberculosis) and HIV programme
#                register (HIV/AIDS)
#   deaths : per GBD cause, national - KNBS registered deaths adjusted for
#            registration completeness; most detailed causes first, then parents
# A national floor is shared to counties in proportion to the values at that step.
# YLD moves with cases, YLL with deaths. Conditions that appear only in another
# source (no tracker record anywhere) are not added. Deaths cannot be raised for a cause
# whose conditions have no deaths at all (nothing to share them by).
# =============================================================================

bod_triangulate_floor <- function(E, tri, programme, knbs_nodes, cond_node, gbd, popck, claims_cells = NULL, dw = NULL) {
  library(data.table)
  T_ <- copy(E[method == "Consensus", .(cond, ck, cases, deaths, yll, yld, dalys)])
  base <- T_[, .(cases0 = sum(cases, na.rm = TRUE), deaths0 = sum(deaths, na.rm = TRUE)), by = cond]
  T_[, `:=`(fc = 1, fd = 1)]
  log <- list()

  # (a1) county x condition floors from SHA claims
  if (!is.null(claims_cells)) {
    cc <- claims_cells[!is.na(ck) & ck %in% popck$ck & cond %in% base$cond, .(cl = sum(patients)), by = .(cond, ck)]
    T_ <- merge(T_, cc, by = c("cond", "ck"), all = TRUE)
    new <- which(is.na(T_$fc))               # claims for a county with no tracker record of the condition
    for (v in c("cases", "deaths", "yll")) set(T_, new, v, 0)
    set(T_, new, "fc", 1); set(T_, new, "fd", 1)
    up1 <- which(!is.na(T_$cl) & T_$cl > fcoalesce(T_$cases, 0))
    before <- T_[, .(cons = sum(cases, na.rm = TRUE)), by = cond]
    raised <- T_[up1, .(counties = .N), by = cond]
    set(T_, up1, "cases", T_$cl[up1])
    after <- T_[, .(tri = sum(cases, na.rm = TRUE)), by = cond]
    lg <- merge(merge(raised, before, by = "cond"), after, by = "cond")
    log[[1]] <- lg[, .(level = "condition x county", id = cond, measure = "cases", consensus = cons, triangulated = tri,
                       source = "SHA claims (county)", counties_raised = counties)]
    T_[, cl := NULL]
  }

  # (a2) condition-level national floors
  if (!is.null(tri)) {
    s <- as.data.table(tri)[, .(cond = icd_code,
                                util = fcoalesce(as.numeric(util_patients_lower), 0),
                                claims = fcoalesce(as.numeric(claims_patients), 0))]
    if (!is.null(claims_cells)) {
      nc <- claims_cells[, .(n = sum(patients)), by = cond]
      s[, claims := fcoalesce(nc$n[match(cond, nc$cond)], 0)]
    }
    s <- merge(s, T_[, .(now = sum(cases, na.rm = TRUE)), by = cond], by = "cond")
    s[, `:=`(floor = pmax(util, claims), source = fifelse(util >= claims, "Utilisation", "SHA claims"))]
    up <- s[floor > now + 0.5]
    T_[up, on = "cond", `:=`(fc = fifelse(i.now > 0, i.floor / i.now, 1))]
    zero <- up[now == 0]
    if (nrow(zero)) {                       # no Consensus cases to share by: use county population
      pw <- popck[, .(p = mean(population)), by = ck]
      T_[zero, on = "cond", cases := i.floor * pw$p[match(ck, pw$ck)] / sum(pw$p[match(ck, pw$ck)]), by = .EACHI]
    }
    T_[, cases := cases * fc]
    log[[length(log) + 1]] <- up[, .(level = "condition", id = cond, measure = "cases", consensus = now, triangulated = floor, source)]
  }

  # (b) county case floors from programme data
  for (p in programme) {
    conds <- unique(cond_node[cond_node$node == p$node, ]$cond)
    vals <- data.table(ck = names(p$value), v = as.numeric(unlist(p$value)))
    before <- T_[cond %in% conds, sum(cases, na.rm = TRUE)]
    shares <- T_[cond %in% conds, .(w = sum(cases, na.rm = TRUE)), by = cond]
    for (i in seq_len(nrow(vals))) {
      rows <- which(T_$cond %in% conds & T_$ck == vals$ck[i])
      now <- sum(T_$cases[rows], na.rm = TRUE)
      if (!is.finite(vals$v[i]) || vals$v[i] <= now) next
      if (now > 0) {
        k <- vals$v[i] / now
        set(T_, rows, "cases", T_$cases[rows] * k)
      } else if (sum(shares$w) > 0) {       # county has no tracker cases: use the national mix of conditions
        main <- shares$cond[which.max(shares$w)]
        j <- which(T_$cond == main & T_$ck == vals$ck[i])
        if (length(j)) set(T_, j, "cases", vals$v[i]) else
          T_ <- rbind(T_, data.table(cond = main, ck = vals$ck[i], cases = vals$v[i], deaths = 0, yll = 0, yld = NA_real_, dalys = NA_real_, fc = 1, fd = 1))
      }
    }
    log[[length(log) + 1]] <- data.table(level = "cause (county floors)", id = p$node, measure = "cases", consensus = before,
                                         triangulated = T_[cond %in% conds, sum(cases, na.rm = TRUE)], source = p$source)
  }

  # (c) death floors by cause, most detailed level first
  if (length(knbs_nodes)) {
    ids <- setdiff(names(knbs_nodes), "ALL")
    ids <- ids[order(-gbd$level[match(ids, gbd$cause_key)])]
    for (n in ids) {
      conds <- unique(cond_node[cond_node$node == n, ]$cond)
      rows <- which(T_$cond %in% conds)
      now <- sum(T_$deaths[rows], na.rm = TRUE); target <- knbs_nodes[[n]]$adj
      if (!length(target) || !is.finite(target) || target <= now) next
      if (now > 0) {
        k <- target / now
        set(T_, rows, "deaths", T_$deaths[rows] * k); set(T_, rows, "yll", T_$yll[rows] * k)
      }
      log[[length(log) + 1]] <- data.table(level = "cause", id = n, measure = "deaths", consensus = now,
        triangulated = if (now > 0) target else 0, source = if (now > 0) "KNBS (completeness-adjusted)" else "KNBS: not applied, no tracker deaths")
    }
  }
  T_[, yld := cases * unname(dw[cond])]      # YLD follows cases wherever a disability weight exists
  T_[, dalys := yld + yll]
  T_[, `:=`(fc = NULL, fd = NULL, method = "Triangulated")]
  list(est = T_, log = rbindlist(log, fill = TRUE))
}

# Age-sex-year split of the Triangulated figure for the detailed table.
#   d      : detailed-table cells (all methods) before population is joined
#   est    : Triangulated annual averages by condition x county
#   cons_e : engine Consensus annual averages by condition x county
# First the cell values of Consensus are scaled to the engine Consensus. Cases
# added by triangulation then follow the cells where SHA claims patients exceed
# Consensus; where claims do not explain the rise (utilisation, TB, HIV) they
# follow Consensus, then claims, then the national age-sex mix of the condition.
# Claims cover only recent months, so the added cases are the same in every year.
bod_triangulated_cells <- function(d, est, cons_e, claims_cells, years) {
  library(data.table)
  ny <- length(years); keys <- c("county", "age_group", "gender", "cond")
  x <- d[method == "Consensus"]
  nm <- unique(x[, .(ck = .ckey(county), county)])
  cnames <- unique(data.table(ck = .ckey(nm$county), county = nm$county), by = "ck")
  x[, ck := .ckey(county)]
  # a: one row per county x age x sex x condition (annual average over the window)
  a <- x[, .(cc = sum(cases) / ny, dd = sum(deaths) / ny, yy = sum(yll) / ny, rec = sum(records)), by = .(ck, age_group, gender, cond)]
  a[is.na(age_group), age_group := "Unknown"]; a[is.na(gender), gender := "Unknown"]
  a <- a[, lapply(.SD, sum), by = .(ck, age_group, gender, cond), .SDcols = c("cc", "dd", "yy", "rec")]
  cl <- claims_cells[!is.na(ck), .(cl = sum(patients)), by = .(ck, age_group, gender = sex, cond)][cond %in% est$cond & ck %in% cnames$ck]
  a <- merge(a, cl, by = c("ck", "age_group", "gender", "cond"), all = TRUE)
  for (v in c("cc", "dd", "yy", "rec", "cl")) set(a, which(is.na(a[[v]])), v, 0)
  # county x condition pairs that triangulation creates but neither tracker nor claims cover
  miss <- est[cases > 0 | deaths > 0][!a, on = c("ck", "cond")][, .(ck, cond)]
  if (nrow(miss)) {
    mix <- a[, .(m = sum(cc) + sum(rec) * 1e-9), by = .(cond, age_group, gender)]
    ad <- merge(miss, mix[m > 0], by = "cond", allow.cartesian = TRUE)
    ad[, `:=`(cc = 0, dd = 0, yy = 0, rec = 0, cl = 0, m = NULL)]
    a <- rbindlist(list(a, ad), use.names = TRUE)
  }
  a[, natmix := sum(cc), by = .(cond, age_group, gender)]
  a <- merge(a, cons_e[, .(ck, cond, ec = cases, ed = deaths, ey = yll)], by = c("ck", "cond"), all.x = TRUE)
  a <- merge(a, est[, .(ck, cond, tc = cases, td = deaths, ty = yll)], by = c("ck", "cond"))
  for (v in c("ec", "ed", "ey", "tc", "td", "ty")) set(a, which(is.na(a[[v]])), v, 0)
  share <- function(w1, w2, w3, w4, by_ck, by_cond) {        # first weighting with a positive total in the group
    g <- data.table(ck = by_ck, cond = by_cond, w1, w2, w3, w4)
    g[, `:=`(s1 = sum(w1), s2 = sum(w2), s3 = sum(w3), s4 = sum(w4), n = .N), by = .(ck, cond)]
    g[, fifelse(s1 > 0, w1 / s1, fifelse(s2 > 0, w2 / s2, fifelse(s3 > 0, w3 / s3, fifelse(s4 > 0, w4 / s4, 1 / n))))]
  }
  # Consensus cells aligned to the engine county figure, then the amount added by triangulation
  a[, base_c := ec * share(cc, rec, cl, natmix, ck, cond)]
  a[, base_d := ed * share(dd, cc, rec, natmix, ck, cond)]
  a[, base_y := ey * share(yy, dd, rec, natmix, ck, cond)]
  a[, add_c := (tc - ec) * share(pmax(cl - base_c, 0), base_c, cl, natmix, ck, cond)]
  a[, add_d := (td - ed) * share(base_d, base_c, rec, natmix, ck, cond)]
  a[, add_y := (ty - ey) * share(base_y, base_d, base_c, natmix, ck, cond)]
  a[, id := .I]
  # yearly cells: the tracker Consensus of that year, scaled to the engine, plus the (equal) yearly addition
  yr <- x[, .(c1 = sum(cases), d1 = sum(deaths), y1 = sum(yll), records = sum(records)),
          by = .(ck, age_group = fcoalesce(age_group, "Unknown"), gender = fcoalesce(gender, "Unknown"), cond, Year)]
  grid <- a[, .(Year = years), by = id]
  grid <- merge(grid, a[, .(id, ck, age_group, gender, cond, cc, dd, yy, rec, cl, base_c, base_d, base_y, add_c, add_d, add_y)], by = "id")
  grid <- merge(grid, yr, by = c("ck", "age_group", "gender", "cond", "Year"), all.x = TRUE)
  for (v in c("c1", "d1", "y1", "records")) set(grid, which(is.na(grid[[v]])), v, 0)
  # v1 / tot sums to ny over the years, so the yearly values average to the annual figure
  part <- function(v1, tot, base) fifelse(tot > 0, v1 / tot * base, base)
  grid[, `:=`(cases = pmax(part(c1, cc, base_c) + add_c, 0), deaths = pmax(part(d1, dd, base_d) + add_d, 0), yll = pmax(part(y1, yy, base_y) + add_y, 0))]
  # records for small-cell suppression: tracker records plus claims patients (split across years)
  grid[, records := as.integer(records + cl %/% ny + (match(Year, years) <= cl %% ny))]
  grid <- grid[records > 0 | cases > 0 | deaths > 0]
  grid[, county := cnames$county[match(ck, cnames$ck)]]
  grid[age_group == "Unknown", age_group := NA_character_]; grid[gender == "Unknown", gender := NA_character_]
  grid[, .(county, Year, age_group, gender, cond, records, cases, deaths, yll, method = "Triangulated")]
}
