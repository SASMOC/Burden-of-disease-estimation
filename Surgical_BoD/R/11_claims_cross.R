# =============================================================================
# 11_claims_cross.R - claims as a comparison source + combined cross-tab
# =============================================================================
# Claims sources placed beside Methods 1-7 in the same tables:
#   Claims_SHA3   distinct patients with the mapped ICD-11 condition at SHA-paying
#                 facilities (SHA3.parquet, Mar-Dec 2025, mostly primary care),
#                 annualised x 12/9; available by county, sex, age and year (2025).
#                 Morbidity only (claims carry no deaths).
#   Claims_SHA19  SHA-19 surgical patient episodes per intervention (Oct 2024 -
#                 Jul 2026, annualised x 12/22); national only (no geography,
#                 sex or age in the exploded claims file).
# Claims are observed counts, so no sampling interval is attached.
#
# Combined cross-tab: one row per group x county x year x sex x age band with
# cases (morbidity), deaths (mortality) and DALYs - value and 95% interval - for
# Triangulated (higher of M1b and M7 in the cell), SHA3 claims,
# Unadjusted, M1-M5, M7 Bayesian and the median of M1-M5, plus population.
# =============================================================================

trk_age_group <- function(a) {
  br <- c(-Inf, 0, 4, 9, 14, 19, 24, 29, 34, 39, 44, 49, 54, 59, 64, 69, 74, 79, Inf)
  lb <- c("0 - 1", "1-4", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44",
          "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80+")
  as.character(cut(a, br, labels = lb, right = TRUE))
}

sha_prepared <- function(inp) {
  S <- as.data.table(inp$sha)
  S[, `:=`(gender = fifelse(tolower(gender) %in% c("female", "male"), tolower(gender), "unknown"),
           Year = as.numeric(format(admission_date, "%Y")),
           age_ok = !is.na(age) & age >= 0 & age <= 110)]
  S[, age_group := fifelse(age_ok, trk_age_group(age), "Unknown")]
  S[, age_band := fifelse(age_ok, age_band(age_group), "Unknown")]
  S[is.na(county), county := "Unknown"]
  setkey(S, icd)
  S
}

pop_mean <- function(pop, by) {
  p <- pop |> group_by(across(all_of(unique(c(by, "Year"))))) |> summarise(population = sum(population), .groups = "drop")
  p |> group_by(across(all_of(by))) |> summarise(population = mean(population), .groups = "drop")
}

claims_long <- function(inp, grp) {
  if (is.null(inp$sha)) return(NULL)
  f3 <- 12 / CFG$sha3_months
  S <- sha_prepared(inp)
  mem <- grp$mem[Final_Code %in% unique(S$icd), .(gid, icd = Final_Code)]
  sl <- split(mem$icd, mem$gid)
  lv_by <- LEVELS[names(LEVELS) != "keph_level"]
  out <- rbindlist(lapply(names(sl), function(g) {
    x <- S[.(sl[[g]]), nomatch = 0]
    rbindlist(lapply(names(lv_by), function(lv) {
      by <- lv_by[[lv]]
      y <- x[, .(value = uniqueN(national_id) * f3), by = by]
      y[, `:=`(gid = g, level = lv)]
    }), fill = TRUE)
  }), fill = TRUE)
  pop <- inp$pop |> mutate(age_band = age_band(age_group))
  out <- as_tibble(out) |> mutate(source = "Claims_SHA3", measure = "cases", lo = NA_real_, hi = NA_real_)
  out <- map_dfr(unique(out$level), function(lv) {
    by <- lv_by[[lv]]; p <- pop_mean(pop, by)
    if (length(by)) out |> filter(level == lv) |> left_join(p, by = by) else out |> filter(level == lv) |> mutate(population = p$population)
  })
  rate <- out |> mutate(measure = "prev_rate", value = 1e5 * value / population)
  # SHA-19 surgical episodes: national, interventions only
  s19 <- grp$groups |> filter(group_type == "Intervention") |>
    left_join(inp$map |> dplyr::select(no, sha_episodes), by = "no") |>
    transmute(gid, level = "national", source = "Claims_SHA19", measure = "cases",
              value = sha_episodes * 12 / CFG$sha_months, lo = NA_real_, hi = NA_real_,
              population = sum(pop_mean(pop, character(0))$population))
  s19 <- bind_rows(s19, s19 |> mutate(measure = "prev_rate", value = 1e5 * value / population))
  res <- bind_rows(out, rate, s19) |>
    left_join(grp$groups |> dplyr::select(gid, group_type, label, specialty, no), by = "gid")
  cat("  claims rows added:", nrow(res), "\n")
  res
}

# ---- combined cross-tab ------------------------------------------------------
cross_table <- function(inp, grp, six, bay, gids) {
  keys <- c("county", "Year", "gender", "age_band")
  m <- as.data.table(six$main)[gid %in% gids]
  m[, age_band := fifelse(age_group == "Unknown", "Unknown", age_band(age_group))]
  m <- m[, .(cases = sum(cases), deaths = sum(deaths), yld = sum(yld), yll = sum(yll)), by = c("gid", keys, "method")]
  m[, `:=`(cases_lo = pois_lo(cases), cases_hi = pois_hi(cases), deaths_lo = pois_lo(deaths), deaths_hi = pois_hi(deaths))]
  m[, `:=`(daly = yld + yll,
           daly_lo = fifelse(cases > 0, yld * cases_lo / cases, 0) + fifelse(deaths > 0, yll * deaths_lo / deaths, 0),
           daly_hi = fifelse(cases > 0, yld * cases_hi / cases, 0) + fifelse(deaths > 0, yll * deaths_hi / deaths, 0))]
  m[, c("yld", "yll") := NULL]
  meas <- c("cases", "deaths", "daly")
  long <- rbindlist(lapply(meas, function(ms)
    m[, .(gid, county, Year, gender, age_band, source = method, measure = ms,
          value = get(ms), lo = get(paste0(ms, "_lo")), hi = get(paste0(ms, "_hi")))]))
  med <- long[source %in% ADJ_METHODS, .(value = median(value), lo = min(value), hi = max(value)),
              by = c("gid", keys, "measure")][, source := "Median_M1_M5"]
  long <- rbind(long, med, use.names = TRUE)
  if (!is.null(bay) && !is.null(bay$cells)) {
    b <- as.data.table(bay$cells)[as.data.table(grp$groups)[gid %in% gids, .(gid, sig)], on = "sig",
                                  allow.cartesian = TRUE, nomatch = 0]
    long <- rbind(long, b[, .(gid, county, Year, gender, age_band, source = "Bayesian", measure,
                              value = median, lo, hi)], use.names = TRUE)
  }
  if (!is.null(inp$sha)) {
    S <- sha_prepared(inp)
    mem <- grp$mem[gid %in% gids & Final_Code %in% unique(S$icd), .(gid, icd = Final_Code)]
    cl <- rbindlist(lapply(split(mem$icd, mem$gid), function(cds) S[.(cds), nomatch = 0][
      , .(value = uniqueN(national_id) * 12 / CFG$sha3_months), by = keys]), idcol = "gid")
    long <- rbind(long, cl[, .(gid, county, Year, gender, age_band, source = "Claims_SHA3", measure = "cases",
                               value, lo = NA_real_, hi = NA_real_)], use.names = TRUE)
  }
  # Triangulated = highest of the candidate sources in each cell (interval of the selected source)
  tri <- long[source %in% CFG$tri_sources & !is.na(value), .SD[which.max(value)], by = c("gid", keys, "measure")]
  tri[, `:=`(tri_from = source, source = "Triangulated")]
  sel <- data.table::dcast(tri, gid + county + Year + gender + age_band ~ measure, value.var = "tri_from")
  setnames(sel, intersect(c("cases", "deaths", "daly"), names(sel)),
           paste0("Triangulated source - ", c(cases = "morbidity", deaths = "mortality", daly = "DALYs")[intersect(c("cases", "deaths", "daly"), names(sel))]))
  long <- rbind(long, tri[, tri_from := NULL], use.names = TRUE)
  long[, col := paste(measure, source, sep = "__")]
  w <- data.table::dcast(long, gid + county + Year + gender + age_band ~ col, value.var = c("value", "lo", "hi"))
  # order columns: measure -> source -> value/lo/hi, drop all-empty ones
  srcs <- c("Triangulated", "Claims_SHA3", METHODS, "Bayesian", "Median_M1_M5")
  ord <- unlist(lapply(meas, function(ms) unlist(lapply(srcs, function(s)
    paste0(c("value_", "lo_", "hi_"), ms, "__", s)))))
  ord <- intersect(ord, names(w))
  w <- w[, c("gid", keys, ord), with = FALSE]
  w <- merge(w, sel, by = c("gid", keys), all.x = TRUE)
  empty <- names(w)[vapply(w, function(z) all(is.na(z)), logical(1))]
  if (length(empty)) w[, (empty) := NULL]
  p <- inp$pop |> mutate(age_band = age_band(age_group)) |>
    group_by(county, Year, gender, age_band) |> summarise(population = sum(population), .groups = "drop")
  w <- merge(w, as.data.table(p), by = keys, all.x = TRUE)
  w <- merge(as.data.table(grp$groups)[, .(gid, group_type, label)], w, by = "gid")
  setcolorder(w, c("gid", "group_type", "label", keys, "population"))
  # readable headers
  nm <- names(w)
  nice <- function(x) {
    if (!str_detect(x, "__")) return(x)
    part <- str_match(x, "^(value|lo|hi)_(\\w+?)__(.+)$")
    ms <- c(cases = "Morbidity cases", deaths = "Mortality deaths", daly = "DALYs")[[part[3]]]
    src <- coalesce(SRC_LAB[part[4]], part[4])
    paste0(ms, " - ", src, c(value = "", lo = " - lower 95%", hi = " - upper 95%")[[part[2]]])
  }
  setnames(w, nm, vapply(nm, nice, ""))
  setorderv(w, c("gid", "county", "Year", "gender", "age_band"))
  w[]
}

write_cross <- function(inp, grp, six, bay) {
  od <- CFG$out_dir; stamp <- format(Sys.Date(), "%Y%m%d")
  agg <- grp$groups$gid[grp$groups$group_type %in% c("Specialty (deduplicated)", "All surgical conditions (deduplicated)")]
  x_agg <- cross_table(inp, grp, six, bay, agg)
  # interventions: written in chunks to a parquet dataset (too many rows for Excel)
  pdir <- file.path(od, paste0("Cross_tab_age_sex_county_year_", stamp))
  dir.create(pdir, showWarnings = FALSE)
  ints <- grp$groups$gid[grp$groups$group_type %in% c("Intervention", "Condition")]
  for (ch in split(ints, ceiling(seq_along(ints) / 60))) {
    x <- cross_table(inp, grp, six, bay, ch)
    arrow::write_parquet(x, file.path(pdir, paste0(ch[1], "_", ch[length(ch)], ".parquet")))
    rm(x); gc()
  }
  arrow::write_parquet(x_agg, file.path(pdir, "ALL_and_specialties.parquet"))
  cat("  cross-tab: aggregated groups", nrow(x_agg), "rows; interventions in", pdir, "\n")
  x_agg
}
