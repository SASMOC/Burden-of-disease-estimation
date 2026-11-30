# =============================================================================
# 06_attendance.R - facility attendance profile and geography of reporting
# =============================================================================
# Tracker (KHIS M&M, 2022-2025): admissions/deaths by county, sub-county and
#   facility, number of reporting facilities, KEPH level, ownership, sex, age,
#   median length of stay, in-facility case fatality, trend.
# SHA claims for the same conditions (SHA3.parquet, Mar-Dec 2025, mostly
#   primary care): distinct patients by county, sub-county (facility-name match
#   to KMHFL), facility, KEPH level and ownership. Shows where people with these
#   conditions present to SHA-paying facilities - not surgical volume.
# SHA-19 surgical claims (optional file CFG$sha_surgical): distinct patients
#   per intervention by county and facility, used when the extract is supplied.
# KHIS aggregate: no general surgical-condition aggregate is available locally.
# =============================================================================

pct <- function(n, d) ifelse(d > 0, round(100 * n / d, 1), NA_real_)
owner_class <- function(x) case_when(
  x == "Ministry of Health" ~ "Public (MOH)",
  str_detect(x, regex("faith|mission|church|catholic|christian|islam|muslim|fbo", TRUE)) ~ "Faith-based",
  str_detect(x, regex("private|company", TRUE)) ~ "Private",
  is.na(x) ~ "Unknown", TRUE ~ "Other public / NGO")

run_attendance <- function(inp, grp) {
  trk <- as.data.table(inp$trk)[, owner := owner_class(owner_type_name)]
  mem <- grp$mem[, .(gid, Final_Code)]
  R <- merge(mem, trk, by = "Final_Code", allow.cartesian = TRUE)
  R[, adm := mode == "Morbidity"][, dth := mode == "Mortality"]

  # ---- per-group profile -----------------------------------------------------
  prof <- R[, .(
    tracker_admissions_2022_2025 = sum(adm), tracker_deaths_2022_2025 = sum(dth),
    admissions_change_2023_2025_pct = pct(sum(adm & Year == 2025) - sum(adm & Year == 2023), sum(adm & Year == 2023)),
    pct_level_4_6 = pct(sum(adm & keph_level_name %in% c("Level 4", "Level 5", "Level 6")), sum(adm)),
    pct_level_2_3 = pct(sum(adm & keph_level_name %in% c("Level 2", "Level 3")), sum(adm)),
    pct_public_moh = pct(sum(adm & owner == "Public (MOH)"), sum(adm)),
    pct_private_faith = pct(sum(adm & owner %in% c("Private", "Faith-based")), sum(adm)),
    pct_female = pct(sum(adm & gender == "female"), sum(adm & gender %in% c("female", "male"))),
    pct_children_u15 = pct(sum(adm & age_group %in% c("0 - 1", "1-4", "5-9", "10-14")), sum(adm)),
    median_los_days = as.numeric(median(los_days[adm & !is.na(los_days) & los_days >= 0 & los_days <= 365])),
    case_fatality_pct = pct(sum(dth), sum(adm) + sum(dth)),
    reporting_facilities = uniqueN(facility_code[!is.na(facility_code)]),
    reporting_subcounties = uniqueN(paste(county, sub_county)[!is.na(sub_county)]),
    reporting_counties = uniqueN(county[!is.na(county)])), by = gid]
  topc <- R[adm == TRUE, .N, by = .(gid, county)][order(gid, -N)][
    , .(top3_counties = paste0(head(replace_na(county, "Unknown"), 3), " (",
                               head(percent(N / sum(N), 1), 3), ")", collapse = "; ")), by = gid]
  prof <- merge(prof, topc, by = "gid", all.x = TRUE)

  # ---- geography of tracker reporting ----------------------------------------
  geo <- function(by) R[, .(admissions = sum(adm), deaths = sum(dth),
                            facilities = uniqueN(facility_code[!is.na(facility_code)])), by = c("gid", by)]
  trk_county <- geo("county")
  trk_subcounty <- geo(c("county", "sub_county"))
  trk_facility <- R[, .(admissions = sum(adm), deaths = sum(dth),
                        first_year = min(Year), last_year = max(Year), years_reporting = uniqueN(Year)),
                    by = .(gid, county, sub_county, facility_code, facility, keph_level_name, owner)]
  trk_year_county <- R[, .(admissions = sum(adm), deaths = sum(dth)), by = .(gid, county, Year)]
  trk_month <- trk[!is.na(DateTime), .(records = .N), by = .(month = floor_date(as.Date(DateTime), "month"), mode)]

  # ---- SHA3 claims for the same conditions -------------------------------------
  sha_geo <- NULL
  if (!is.null(inp$sha)) {
    S <- as.data.table(inp$sha)
    S[, gender := fifelse(tolower(gender) %in% c("female", "male"), tolower(gender), "unknown")]
    S[, age_band := fifelse(is.na(age) | age < 0 | age > 110, "Unknown",
                     as.character(cut(age, c(-1, 4, 14, 29, 44, 59, 200), labels = c("00-04", "05-14", "15-29", "30-44", "45-59", "60+"))))]
    setkey(S, icd)
    smem <- grp$mem[Final_Code %in% unique(S$icd), .(gid, icd = Final_Code)]
    sl <- split(smem$icd, smem$gid)
    one <- function(g, by) {
      x <- S[.(sl[[g]]), nomatch = 0]
      if (!nrow(x)) return(NULL)
      x[, .(sha_patients = uniqueN(national_id), sha_claims = .N, sha_facilities = uniqueN(provider_name)), by = by][, gid := g][]
    }
    sha_geo <- list(
      national = rbindlist(lapply(names(sl), one, by = character(0))),
      county = rbindlist(lapply(names(sl), one, by = "county")),
      subcounty = rbindlist(lapply(names(sl), one, by = c("county", "sub_county"))),
      facility = rbindlist(lapply(names(sl), one, by = c("county", "sub_county", "provider_name", "keph_level", "ownership"))),
      keph = rbindlist(lapply(names(sl), one, by = "keph_level")),
      sex = rbindlist(lapply(names(sl), one, by = "gender")),
      age_band = rbindlist(lapply(names(sl), one, by = "age_band")),
      ownership = rbindlist(lapply(names(sl), one, by = "ownership")))
    cat("  SHA3 condition geography: groups with claims", nrow(sha_geo$national), "\n")
  }

  # ---- optional SHA-19 surgical claims extract -------------------------------
  surg <- NULL
  if (file.exists(CFG$sha_surgical)) {
    s19 <- fread(CFG$sha_surgical) |> janitor::clean_names()
    nm  <- names(s19)
    col <- function(p) nm[str_detect(nm, p)][1]
    iv <- col("intervention_name|intervention$"); cty <- col("^county"); fac <- col("provider|facility_name")
    pid <- col("cr_id|national_id|patient")
    if (any(is.na(c(iv, cty, fac, pid)))) {
      warning("SHA-19 extract found but expected columns (intervention, county, provider, patient id) not identified")
    } else {
      s19 <- s19 |> transmute(intervention = .data[[iv]], county = fix_county_names(str_to_title(.data[[cty]])),
                              facility = .data[[fac]], pid = .data[[pid]]) |>
        inner_join(inp$map |> dplyr::select(no, intervention), by = "intervention") |>
        mutate(gid = paste0("I", str_pad(no, 3, pad = "0")))
      surg <- list(county = s19 |> group_by(gid, county) |> summarise(sha19_patients = n_distinct(pid), .groups = "drop"),
                   facility = s19 |> group_by(gid, county, facility) |> summarise(sha19_patients = n_distinct(pid), .groups = "drop"))
      cat("  SHA-19 surgical claims extract used:", nrow(s19), "lines\n")
    }
  } else cat("  SHA-19 surgical claims extract not supplied (", CFG$sha_surgical, ") - surgical utilisation geography skipped\n")

  list(profile = as_tibble(prof), trk_county = as_tibble(trk_county), trk_subcounty = as_tibble(trk_subcounty),
       trk_facility = as_tibble(trk_facility), trk_year_county = as_tibble(trk_year_county),
       trk_month = as_tibble(trk_month), sha = sha_geo, sha19 = surg)
}
