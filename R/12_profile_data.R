# =============================================================================
# 12_profile_data.R - data for the Overview "county health profile" animation:
# 2019 census population, projected population, life expectancy, and morbidity /
# mortality records by age and sex under each classical method.
# Needs R/11_flow_figures.R (bod_residence_key) to be sourced first.
# =============================================================================

PF_AGES <- c("0-4", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44",
             "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80+")
PF_METHODS <- c("Unadjusted", "M1_Facility", "M2_Catchment", "M3_BedCapacity",
                "M1b_Level4_6", "M5_MOH718", "Consensus")
PF_CENSUS <- "config/census2019_county_age_sex.csv"
PF_LT     <- "Cache/cema_life_table.rds"
PF_E0     <- "config/life_expectancy_national.csv"

# 2019 Kenya Population and Housing Census, Vol III Table 2.3 (via rKenyaCensus), kept as a CSV
pf_census <- function() {
  if (!file.exists(PF_CENSUS)) {
    x <- as.data.frame(rKenyaCensus::V3_T2.3)
    x <- x[x$SubCounty == "ALL", ]
    g <- gsub(" ", "", x$Age)
    band <- c("0" = "0-4", "1" = "0-4", "2" = "0-4", "3" = "0-4", "4" = "0-4")[g]
    grp <- ifelse(g %in% PF_AGES[2:16], g, NA)
    old <- g %in% c("80-84", "85-89", "90-94", "95-99", "100+")
    x$band <- ifelse(g == "0-4", "0-4", ifelse(!is.na(grp), grp, ifelse(old, "80+", NA)))
    x <- x[!is.na(x$band), c("County", "band", "Female", "Male")]
    x <- stats::aggregate(cbind(Female, Male) ~ County + band, data = x, FUN = sum)
    utils::write.csv(x, PF_CENSUS, row.names = FALSE)
  }
  utils::read.csv(PF_CENSUS)
}

# CEMA life tables with KNBS projected population (web download, cached for offline runs)
pf_life_table <- function() {
  url <- "https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv"
  x <- tryCatch(as.data.frame(vroom::vroom(url, show_col_types = FALSE)), error = function(e) NULL)
  if (!is.null(x) && "life_expectancy" %in% names(x)) saveRDS(x, PF_LT) else x <- readRDS(PF_LT)
  apply_knbs_population(x)     # population is always the KNBS projection
}

# Vital statistics (civil registration, KNBS) deaths by county, sex and age, used to
# triangulate the deaths in the county profile.
#   level  : registered and expected deaths per county, 2024 (completeness file)
#   shape  : age-sex pattern of registered deaths, 2021 (the finest age bands whose
#            county figures add up to the national figure; 2022 is not usable)
# In the 2021 file both rows of ages 15-19 and 45-49 carry the same sex label, so
# those two totals are split using the sex ratio of the neighbouring age groups.
# "adjusted" = expected deaths, i.e. registered / completeness, applied equally to
# every age and sex. The last 75+ band is split into 75-79 and 80+ using the split
# of tracker death records.
PF_CRVS <- "deaths_crvs.rds"
PF_COMP <- "Cache/knbs_county_completeness_2024.rds"
pf_vital <- function(keys, share80) {
  library(data.table)
  if (!file.exists(PF_CRVS) || !file.exists(PF_COMP)) return(NULL)
  fk <- function(x) { k <- .ckey(x); k[k == "nairobicity"] <- "nairobi"; k[k == "makueini"] <- "makueni"; k }
  d <- as.data.table(readRDS(PF_CRVS)); setnames(d, 1, "area")
  d <- d[year == 2021 & tolower(area) != "kenya" & !is.na(deaths) & age_category != "not stated"]
  d[, `:=`(ck = fk(area), a = as.character(age_category))]
  d[a == "440-44", a := "40-44"]; d[a %in% c("<1", "1-4"), a := "0-4"]
  x <- d[, .(n = sum(deaths)), by = .(ck, a, sex = as.character(gender))]
  male_share <- function(bands) x[a %in% bands, sum(n[sex == "male"]) / sum(n)]
  for (fix in list(list("15-19", c("10-14", "20-24")), list("45-49", c("40-44", "50-54")))) {
    ms <- male_share(fix[[2]]); tot <- x[a == fix[[1]], .(n = sum(n)), by = .(ck, a)]
    x <- rbind(x[a != fix[[1]]], tot[, .(ck, a, sex = "female", n = n * (1 - ms))], tot[, .(ck, a, sex = "male", n = n * ms)])
  }
  old <- x[a == "75+"]
  x <- rbind(x[a != "75+"], old[, .(ck, a = "75-79", sex, n = n * (1 - share80[match(sex, c("female", "male"))]))],
             old[, .(ck, a = "80+", sex, n = n * share80[match(sex, c("female", "male"))])])
  x[, share := n / sum(n), by = ck]
  comp <- as.data.table(readRDS(PF_COMP)); comp[, ck := fk(county)]
  stopifnot(all(keys %in% x$ck), all(keys %in% comp$ck), all(x$a %in% PF_AGES), all(x$sex %in% c("female", "male")))
  KE <- length(keys) + 1L
  arr <- function(col) {
    out <- array(0, c(17, 2, KE))
    y <- x[ck %in% keys]; tot <- comp[[col]][match(y$ck, comp$ck)]
    out[cbind(match(y$a, PF_AGES), match(y$sex, c("female", "male")), match(y$ck, keys))] <- y$share * tot
    out[, , KE] <- apply(out[, , seq_along(keys)], c(1, 2), sum)
    out
  }
  reg <- arr("registered"); adj <- arr("expected")
  cat(sprintf("[profile] vital statistics 2024: registered deaths %s | adjusted for registration completeness %s (%.0f%% complete)\n",
              format(round(sum(reg[, , KE])), big.mark = ","), format(round(sum(adj[, , KE])), big.mark = ","), 100 * sum(reg[, , KE]) / sum(adj[, , KE])))
  list(reg = round(as.vector(reg), 1), adj = round(as.vector(adj), 1), year = 2024, pattern_year = 2021,
       reg_total = round(sum(reg[, , KE])), adj_total = round(sum(adj[, , KE])))
}

bod_profile <- function(years, counties) {
  library(data.table)
  keys <- counties$ck; NCO <- length(keys); KE <- NCO + 1L      # last area = Kenya
  band5 <- function(a) { a <- gsub(" ", "", a); a[a %in% c("<1", "0-1", "1-4", "4-Jan")] <- "0-4"
    a[a == "9-May"] <- "5-9"; a[a == "14-Oct"] <- "10-14"; a }
  # array [age, sex(female, male), area]
  cen <- pf_census(); ck <- .ckey(cen$County)
  stopifnot(all(keys %in% ck))
  census <- array(0, c(17, 2, KE))
  i <- cbind(match(cen$band, PF_AGES), 1L, match(ck, keys)); census[i] <- cen$Female
  i[, 2] <- 2L; census[i] <- cen$Male
  census[, , KE] <- apply(census[, , seq_len(NCO)], c(1, 2), sum)

  lt <- as.data.table(pf_life_table())
  lt[, `:=`(k = match(.ckey(county), keys), s = match(sex, c("female", "male")), age = band5(age_group))]
  proj <- array(0, c(17, 2, KE, length(years)))
  le <- array(NA_real_, c(17, 2, KE, length(years))); le0 <- array(NA_real_, c(2, KE, length(years)))
  for (j in seq_along(years)) {
    y <- min(years[j], max(lt$year_le))
    d <- lt[year_le == y & !is.na(k) & !is.na(s)]
    p <- d[age %in% PF_AGES, .(p = sum(population)), by = .(a = match(age, PF_AGES), s, k)]
    proj[cbind(p$a, p$s, p$k, j)] <- p$p
    proj[, , KE, j] <- apply(proj[, , seq_len(NCO), j], c(1, 2), sum)
    # life expectancy for 0-4 is the value at ages 1-4 and under 1, population weighted
    e <- d[age %in% PF_AGES, .(e = weighted.mean(life_expectancy, population)), by = .(a = match(age, PF_AGES), s, k)]
    le[cbind(e$a, e$s, e$k, j)] <- e$e
    b <- d[gsub(" ", "", age_group) %in% c("<1", "0-1"), .(e = weighted.mean(life_expectancy, population), p = sum(population)), by = .(s, k)]
    le0[cbind(b$s, b$k, j)] <- b$e
    # Kenya = population-weighted mean of the county life tables
    for (ss in 1:2) {
      le0[ss, KE, j] <- weighted.mean(le0[ss, seq_len(NCO), j], proj[1, ss, seq_len(NCO), j], na.rm = TRUE)
      for (a in 1:17) le[a, ss, KE, j] <- weighted.mean(le[a, ss, seq_len(NCO), j], proj[a, ss, seq_len(NCO), j], na.rm = TRUE)
    }
  }

  # Anchor to the national life expectancy at birth in PF_E0 (if present): every county and age value of a
  # sex is scaled by the same ratio, so the CEMA county pattern is kept and Kenya equals the national figure.
  e0_info <- NULL
  if (file.exists(PF_E0)) {
    nat <- utils::read.csv(PF_E0)
    ss_i <- match(nat$sex, c("female", "male")); stopifnot(setequal(ss_i, 1:2), all(is.finite(nat$e0)))
    before <- vapply(1:2, function(ss) mean(le0[ss, KE, ]), 0)
    for (i in seq_along(ss_i)) for (j in seq_along(years)) {
      ss <- ss_i[i]; ratio <- nat$e0[i] / le0[ss, KE, j]
      le0[ss, , j] <- le0[ss, , j] * ratio; le[, ss, , j] <- le[, ss, , j] * ratio
    }
    e0_info <- list(female = nat$e0[ss_i == 1], male = nat$e0[ss_i == 2], source = nat$source[1],
                    cema_female = round(before[1], 1), cema_male = round(before[2], 1))
    cat(sprintf("[profile] life expectancy anchored: female %.1f -> %.1f, male %.1f -> %.1f | counties with male above female: %d of %d\n",
                before[1], e0_info$female, before[2], e0_info$male,
                sum(rowMeans(le0[2, seq_len(NCO), , drop = FALSE][1, , , drop = FALSE]) > 0 & apply(le0[2, seq_len(NCO), , drop = FALSE], 2, mean) > apply(le0[1, seq_len(NCO), , drop = FALSE], 2, mean)), NCO))
  }

  # records with the weight each classical method gives them (weights follow the treating facility)
  s <- as.data.table(readRDS(BOD_STORE))[Year %in% years & !is.na(county) & !is.na(Final_Code) &
         mode %in% c("Morbidity", "Mortality") & gender %in% c("female", "male")]
  s[, age := match(band5(age_group), PF_AGES)]
  s <- s[!is.na(age)]
  s <- s[, .N, by = .(county, res_county, keph_level_name, Year, mode, gender, age)]
  ref <- load_reference_data(); w <- ref$weightings
  look <- function(a, b) match(a, b)
  wk <- paste(w$county, w$`Keph level`)
  w1 <- w$weights_by_facility[look(paste(s$county, s$keph_level_name), wk)]
  w2 <- w$weight_by_catchment_pop[look(paste(s$county, s$keph_level_name), wk)]
  b3 <- w[!is.na(weght_by_bedcapacity)]; w3 <- b3$weght_by_bedcapacity[look(s$county, b3$county)]
  b4 <- w[!is.na(`weights by_level_4_6`)]; w4 <- b4$`weights by_level_4_6`[look(s$county, b4$county)]
  moh <- as.data.frame(ref$moh_718_rate)
  w5 <- moh$rate1[look(paste(pmin(s$Year, max(moh$year)), s$county), paste(moh$year, moh$county))] / 100
  inv <- function(n, wt) fifelse(is.na(wt) | wt == 0, 0, n / wt)   # same rule as the engine
  s[, `:=`(v1 = as.numeric(N), v2 = inv(N, w1), v3 = inv(N, w2), v4 = inv(N, w3), v5 = inv(N, w4), v6 = inv(N, w5))]
  s[, `:=`(treat = match(.ckey(county), keys), home = match(bod_residence_key(res_county, keys), keys),
           md = match(mode, c("Morbidity", "Mortality")), sx = match(gender, c("female", "male")),
           yr = match(Year, years))]
  V <- paste0("v", 1:6)
  one_basis <- function(col) {
    a <- s[, lapply(.SD, sum), by = .(k = get(col), yr, md, sx, age), .SDcols = V]
    ke <- s[, lapply(.SD, sum), by = .(yr, md, sx, age), .SDcols = V][, k := KE]   # Kenya uses every record
    a <- rbind(a[!is.na(k)], ke, use.names = TRUE)
    a[, v7 := apply(as.matrix(.SD), 1, stats::median), .SDcols = paste0("v", 2:5)]   # M1, M2, M3, M1b (not M5)
    out <- array(0, c(17, 2, 2, KE, length(years), 7))
    for (m in 1:7) out[cbind(a$age, a$sx, a$md, a$k, a$yr, m)] <- a[[paste0("v", m)]]
    round(as.vector(out))
  }
  moh_y <- moh[moh$year %in% years, ]
  cat(sprintf("[profile] census 2019: %s people | records by age and sex: %s | MOH 718 county-years using a substituted national rate: %d of %d\n",
              format(sum(census[, , KE]), big.mark = ","), format(sum(s$N), big.mark = ","),
              sum(is.na(moh_y$rate) | moh_y$rate == 0), nrow(moh_y)))
  old <- s[mode == "Mortality" & age >= 16, .(n = sum(N)), by = .(sx, age)]
  share80 <- vapply(1:2, function(i) old[sx == i & age == 17, sum(n)] / old[sx == i, sum(n)], 0)
  vital <- pf_vital(keys, share80)
  # flattened column-major; the first index (age) runs fastest
  list(vital = vital, ages = PF_AGES, methods = PF_METHODS, years = years, e0_info = e0_info,
       census = as.vector(census), proj = as.vector(proj),
       le = round(as.vector(le), 2), le0 = round(as.vector(le0), 2),
       home = one_basis("home"), treat = one_basis("treat"),
       moh_substituted = sum(is.na(moh_y$rate) | moh_y$rate == 0), moh_total = nrow(moh_y),
       moh_national = as.list(tapply(moh_y$rate1[is.na(moh_y$rate) | moh_y$rate == 0],
                                     moh_y$year[is.na(moh_y$rate) | moh_y$rate == 0], function(z) z[1])),
       no_weight_m1 = round(100 * sum(s$N[is.na(w1) | w1 == 0]) / sum(s$N), 1),
       no_weight_m2 = round(100 * sum(s$N[is.na(w2) | w2 == 0]) / sum(s$N), 1),
       zero_kisumu_l6 = sum(s$N[s$county == "Kisumu" & s$keph_level_name %in% "Level 6" & (is.na(w1) | w1 == 0)]))
}
