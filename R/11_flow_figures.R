# =============================================================================
# 11_flow_figures.R - data for the landing page: county-to-county patient flow
# (residence county -> county of the treating facility), reported vs adjusted
# trends, and age-sex profiles. Everything is aggregated per ICD-11 condition;
# the dashboard sums conditions for whatever is selected.
# =============================================================================

BOD_AGES <- c("0 - 1", "1-4", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39",
              "40-44", "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80+")

# free-text county of residence -> county key; NA = missing, outside Kenya or unrecognised
bod_residence_key <- function(x, county_keys) {
  u <- unique(x)
  k <- tolower(gsub("[^A-Za-z]", "", sub("\\s+county\\s*$", "", trimws(u), ignore.case = TRUE)))
  alias <- c(taiatataveta = "taitataveta", taitataita = "taitataveta", nairobicity = "nairobi",
             bondo = "siaya", kisendo = "siaya", nyabedo = "siaya", sinaga = "siaya", ligega = "siaya",
             kodiaga = "kisumu", rabuor = "kisumu", masogo = "kisumu", mtito = "makueni")
  k <- ifelse(k %in% names(alias), unname(alias[k]), k)
  k[!k %in% county_keys] <- NA_character_
  k[match(x, u)]
}

# one-off: add the residence county to a store created before it was kept
bod_backfill_residence <- function(store) {
  if ("res_county" %in% names(store)) return(store)
  src <- "Cache/dfs_df_clean.rds"
  if (!file.exists(src)) { message("[flow] no residence source; flows will be empty"); store$res_county <- NA_character_; return(store) }
  message("[flow] adding county of residence to the record store (one-off)")
  x <- readRDS(src)
  store$res_county <- as.character(x[["M&MCCoD Usual Residence(County)"]])[match(store$Event, x$Event)]
  rm(x); gc()
  file.copy(BOD_STORE, "Cache/bod_store_before_residence.rds", overwrite = FALSE)
  saveRDS(store, BOD_STORE)
  store
}

bod_story <- function(years, counties, cyc_adj, cy_all, codes) {
  library(data.table)
  s <- bod_backfill_residence(readRDS(BOD_STORE))
  s <- as.data.table(s)[Year %in% years & !is.na(county) & !is.na(Final_Code),
                        .(cond = substr(Final_Code, 1, 4), res_county, county, keph_level_name, gender, age_group, mode)]
  keys <- counties$ck
  s[, d := match(.ckey(county), keys) - 1L]
  s[, o := match(bod_residence_key(res_county, keys), keys) - 1L]
  s[, l := match(keph_level_name, paste("Level", 2:6)) - 1L][is.na(l), l := 5L]      # 5 = level not stated
  s <- s[!is.na(d)]

  # ---- patient flow: same county (s), unknown origin (u), intercounty [origin, destination, level, n] ----
  fl <- s[, .N, by = .(cond, o, d, l)]
  by_level <- function(x) { v <- integer(6); if (nrow(x)) { a <- x[, sum(N), by = l]; v[a$l + 1L] <- a$V1 }; v }
  flow <- lapply(split(fl, by = "cond"), function(x) {
    m <- x[!is.na(o) & o != d]
    list(s = by_level(x[!is.na(o) & o == d]), u = by_level(x[is.na(o)]),
         f = as.vector(t(as.matrix(m[, .(o, d, l, N)]))))
  })

  # ---- age-sex profile: sparse [index, n]; index = mode*36 + sex*18 + age ----
  ag <- s[gender %in% c("female", "male") & age_group %in% BOD_AGES & mode %in% c("Morbidity", "Mortality"),
          .N, by = .(cond, i = (mode == "Mortality") * 36L + (gender == "male") * 18L + match(age_group, BOD_AGES) - 1L)]
  agesex <- lapply(split(ag, by = "cond"), function(x) as.vector(rbind(x$i, x$N)))

  # ---- yearly reported (unadjusted) and adjusted (median of classical methods): [rep cases, rep deaths, adj cases, adj deaths] x years ----
  pick <- function(x) x[, .(cases = sum(cases, na.rm = TRUE), deaths = sum(deaths, na.rm = TRUE)), by = .(cond, Year)]
  rp <- pick(as.data.table(cy_all)[method == "Unadjusted" & Year %in% years])
  ad <- pick(as.data.table(cyc_adj)[Year %in% years])
  tr <- merge(rp, ad, by = c("cond", "Year"), all = TRUE, suffixes = c("_r", "_a"))
  trend <- lapply(split(tr, by = "cond"), function(x) {
    x <- x[match(years, Year)]
    lapply(list(x$cases_r, x$deaths_r, x$cases_a, x$deaths_a), function(v) round(fifelse(is.na(v), 0, as.numeric(v))))
  })

  up <- function(z) { names(z) <- toupper(names(z)); z[intersect(names(z), codes)] }
  cat(sprintf("[flow] %s records | outside home county %.1f%% | unknown residence %.1f%%\n",
              format(nrow(s), big.mark = ","), 100 * s[, mean(!is.na(o) & o != d)], 100 * s[, mean(is.na(o))]))
  list(ages = BOD_AGES, years = years, flow = up(flow), agesex = up(agesex), trend = up(trend), n = nrow(s))
}
