# =============================================================================
# 13_detail_table.R - county x year x age group x sex x condition, all metrics
# -----------------------------------------------------------------------------
# One row per combination that has at least one record, for each classical method
# and for Consensus (median of M1, M2, M3, M1b in that cell). Triangulated adds
# SHA claims and the other floors to Consensus (it adds up to the county table).
# The Bayesian model
# has no sex term and uses six broad age bands, so it has no rows here.
# Weighting, rounding and life expectancy follow bod_classical(), so each
# classical method adds back to the engine totals. Values are for single years
# (the dashboard shows annual averages over the window).
# CONFIDENTIAL: many cells rest on very few records. Keep in Outputs/ (never
# commit) and suppress small cells before sharing. `records` is the number of
# tracker records behind the cell and is what suppression should use.
# =============================================================================

BOD_DETAIL <- "Outputs/bod_detail_county_year_age_sex.parquet"

bod_detail <- function(years, ref_snapshot = readRDS(BOD_REFSNAP), gbd_lookup = NULL, level_chars = 4, tri = NULL, aligned = NULL) {
  library(data.table)
  r <- bod_reference(years)
  s <- as.data.table(readRDS(BOD_STORE))[Year %in% years & !is.na(county) & !is.na(Final_Code) &
                                           mode %in% c("Morbidity", "Mortality")]
  s[, cond := substr(Final_Code, 1, level_chars)]
  a <- s[, .(n = .N), by = .(cond, county, Year, gender, keph_level_name, age_group, mode)]
  rm(s); gc(verbose = FALSE)
  a <- merge(a, as.data.table(r$le), by = c("county", "Year", "gender", "age_group"), all.x = TRUE, sort = FALSE)
  a <- merge(a, as.data.table(r$le_nat), by = c("Year", "gender", "age_group"), all.x = TRUE, sort = FALSE)
  a[, le := fcoalesce(le, le_nat)]

  k1 <- match(paste(a$county, a$keph_level_name), paste(r$w_fac$county, r$w_fac$`Keph level`))
  k2 <- match(paste(a$county, a$keph_level_name), paste(r$w_cat$county, r$w_cat$`Keph level`))
  w <- list(Unadjusted     = rep(1, nrow(a)),
            M1_Facility    = r$w_fac$weights_by_facility[k1],
            M2_Catchment   = r$w_cat$weight_by_catchment_pop[k2],
            M3_BedCapacity = r$w_bed$weght_by_bedcapacity[match(a$county, r$w_bed$county)],
            M1b_Level4_6   = r$w_l46$`weights by_level_4_6`[match(a$county, r$w_l46$county)],
            M5_MOH718      = r$moh$rate1[match(paste(a$Year, a$county), paste(r$moh$year, r$moh$county))] / 100)
  keys <- c("county", "Year", "age_group", "gender", "cond")
  cells <- NULL; long <- vector("list", length(w))
  for (i in seq_along(w)) {
    wt <- w[[i]]
    v <- round(a$n / bod_w(wt))
    x <- a[, ..keys]
    x[, `:=`(records = a$n, cases = v * (a$mode == "Morbidity"), deaths = v * (a$mode == "Mortality"),
             yll = v * (a$mode == "Mortality") * fcoalesce(a$le, 0))]
    long[[i]] <- x[, lapply(.SD, sum), by = keys, .SDcols = c("records", "cases", "deaths", "yll")][, method := names(w)[i]]
  }
  d <- rbindlist(long); rm(long, a); gc(verbose = FALSE)
  # Consensus: median of the four methods in each cell
  cons <- data.table::dcast(d[method %in% c("M1_Facility", "M2_Catchment", "M3_BedCapacity", "M1b_Level4_6")],
                county + Year + age_group + gender + cond + records ~ method, value.var = c("cases", "deaths", "yll"))
  med4 <- function(p) { m <- as.matrix(cons[, paste0(p, "_", c("M1_Facility", "M2_Catchment", "M3_BedCapacity", "M1b_Level4_6")), with = FALSE])
    lo <- pmin(m[, 1], m[, 2], m[, 3], m[, 4]); hi <- pmax(m[, 1], m[, 2], m[, 3], m[, 4]); (rowSums(m) - lo - hi) / 2 }
  cm <- cons[, c(keys, "records"), with = FALSE]
  cm[, `:=`(cases = med4("cases"), deaths = med4("deaths"), yll = med4("yll"), method = "Consensus")]
  d <- rbindlist(list(d, cm), use.names = TRUE); rm(cons, cm); gc(verbose = FALSE)

  # Triangulated: tri = list(est, consensus, cells), see R/14_triangulate_floor.R
  if (!is.null(tri)) {
    tc <- bod_triangulated_cells(d, tri$est, tri$consensus, tri$cells, years)
    # Consensus cells aligned to the county table (which includes the Bayesian fits)
    none <- data.table(cond = character(), ck = character(), sex = character(), age_group = character(), patients = numeric())
    ce <- bod_triangulated_cells(d, tri$consensus, tri$consensus, none, years)[, method := "Consensus"]
    d <- rbindlist(list(d[method != "Consensus"], ce, tc), use.names = TRUE); rm(tc, ce); gc(verbose = FALSE)
    if (!is.null(aligned)) d <- bod_align_detail(d, aligned)   # programme cases in every method (R/26)
  }

  # YLD / DALYs only where a disability weight exists (never guessed)
  d[, yld := cases * unname(ref_snapshot$dw[cond])]
  d[, dalys := yld + yll]
  # projected population of the same county, year, sex and age group (rates are NA when age or sex is unknown)
  pop <- as.data.table(r_population())
  d[, ck := .ckey(county)]
  d <- merge(d, pop, by = c("ck", "Year", "gender", "age_group"), all.x = TRUE, sort = FALSE)
  d[, `:=`(prevalence_per_100k = cases / population * 1e5, mortality_per_100k = deaths / population * 1e5,
           daly_rate_per_100k = dalys / population * 1e5)]
  d[is.na(age_group), age_group := "Unknown"]; d[is.na(gender), gender := "Unknown"]
  d[, condition := unname(ref_snapshot$names[cond])]
  d[, gbd_cause := if (is.null(gbd_lookup)) NA_character_ else unname(gbd_lookup[cond])]
  setnames(d, c("Year", "gender", "cond"), c("year", "sex", "icd11_code"))
  d <- d[, .(county, year, age_group, sex, icd11_code, condition, gbd_cause, method, records, population,
             cases, deaths, yll, yld, dalys, prevalence_per_100k, mortality_per_100k, daly_rate_per_100k)]
  setorder(d, method, county, year, icd11_code, sex, age_group)
  arrow::write_parquet(d, BOD_DETAIL, chunk_size = 100000)
  cat(sprintf("[detail] %s rows (%s per method) | cells with fewer than 5 records: %.0f%% | -> %s\n",
              format(nrow(d), big.mark = ","), format(nrow(d[method == "Unadjusted"]), big.mark = ","),
              100 * d[method == "Unadjusted", mean(records < 5)], BOD_DETAIL))
  # reconciliation: yearly cells must add back to the engine's county totals
  invisible(d[, .(cases = sum(cases) / length(years), deaths = sum(deaths) / length(years), yll = sum(yll) / length(years)), by = method])
}

# population by county, year, sex and the tracker's age groups
r_population <- function() {
  p <- data.table::as.data.table(pf_life_table())
  p[, age_group := gsub("^<1$", "0 - 1", age_group)]
  p[, age_group := fix_age_groups(dplyr::recode(age_group, "4-Jan" = "1-4", "9-May" = "5-9", "14-Oct" = "10-14"))]
  have <- sort(unique(p$year_le))
  p[, .(population = sum(population)), by = .(ck = .ckey(fix_county_names(county)), Year = year_le, gender = sex, age_group)]
}

# Bayesian rows: county x year x six age bands x condition, with 95% intervals.
# The model has no sex term, so sex is "Both". Built from the files the refit
# writes to Cache/bayes_cells/. Only fits that passed the engine's plausibility
# screen (those with Bayesian rows in the county table) are kept; where the deaths
# side was rejected, deaths, YLL and DALYs are left empty. Conditions without a
# fitted model have no rows (no classical fallback here), so the rows do not add
# up to the dashboard's Bayesian totals. Single-year values.
BOD_DETAIL_BAYES <- "Outputs/bod_detail_bayes_county_year_ageband.parquet"
bod_detail_bayes <- function(years, county_est = readRDS(BOD_COUNTY)$est, cells_dir = BOD_BAYES_CELLS,
                             out = BOD_DETAIL_BAYES, ref_snapshot = readRDS(BOD_REFSNAP), gbd_lookup = NULL, level_chars = 4, aligned = NULL) {
  library(data.table)
  files <- list.files(cells_dir, "\\.rds$", full.names = TRUE)
  if (!length(files)) { cat("[detail] no Bayesian year and age results yet (they are saved when the models are refitted)\n"); return(invisible(NULL)) }
  window <- paste(min(years), max(years), sep = "-")
  d <- rbindlist(lapply(files, function(f) { x <- readRDS(f); if (x$window != window) NULL else data.table(cond = x$cond, x$cells) }))
  if (!nrow(d)) return(invisible(NULL))
  ok <- as.data.table(county_est)[method == "Bayesian", .(cond, ck, has_deaths = !is.na(deaths))]
  d <- merge(d, ok, by = c("cond", "ck"))
  dcols <- grep("^(deaths|yll|dalys)", names(d), value = TRUE)
  d[has_deaths == FALSE, (dcols) := NA_real_]
  # fitted conditions already carry the adjusted cases (fitted on them): not rescaled
  # tracker records behind each row (for hiding small values); not the weighted counts the model is fitted to
  s <- as.data.table(readRDS(BOD_STORE))[Year %in% years & !is.na(county) & !is.na(Final_Code) & mode %in% c("Morbidity", "Mortality")]
  s[, `:=`(cond = substr(Final_Code, 1, level_chars), ck = .ckey(county), age_band = .age_band(age_group))]
  rec <- s[!is.na(age_band), .(records = .N), by = .(cond, ck, Year, age_band)]
  nm <- unique(s[, .(ck, county)], by = "ck"); rm(s)
  d <- merge(d, rec, by = c("cond", "ck", "Year", "age_band"), all.x = TRUE)
  d[is.na(records), records := 0L]
  for (v in c("", "_lo", "_hi")) {
    d[, paste0("prevalence_per_100k", v) := get(paste0("cases", v)) / population * 1e5]
    d[, paste0("mortality_per_100k", v) := get(paste0("deaths", v)) / population * 1e5]
    d[, paste0("daly_rate_per_100k", v) := get(paste0("dalys", v)) / population * 1e5]
  }
  d[, `:=`(county = nm$county[match(ck, nm$ck)], year = as.integer(Year), age_group = sub("^00-04$", "0-4", sub("^05-14$", "5-14", age_band)),
           sex = "Both", icd11_code = cond, condition = unname(ref_snapshot$names[cond]), method = "Bayesian",
           gbd_cause = if (is.null(gbd_lookup)) NA_character_ else unname(gbd_lookup[cond]))]
  metrics <- c("cases", "deaths", "yll", "yld", "dalys", "prevalence_per_100k", "mortality_per_100k", "daly_rate_per_100k")
  d <- d[, c("county", "year", "age_group", "sex", "icd11_code", "condition", "gbd_cause", "method", "records", "population",
             as.vector(rbind(metrics, paste0(metrics, "_lo"), paste0(metrics, "_hi")))), with = FALSE]
  setorder(d, county, year, icd11_code, age_group)
  arrow::write_parquet(d, out, chunk_size = 100000)
  cat(sprintf("[detail] Bayesian: %s rows, %d fitted conditions -> %s\n", format(nrow(d), big.mark = ","), uniqueN(d$icd11_code), out))
  invisible(d)
}
