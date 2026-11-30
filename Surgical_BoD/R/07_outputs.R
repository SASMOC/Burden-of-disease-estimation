# =============================================================================
# 07_outputs.R - workbooks, charts, maps and the tidy dataset
# =============================================================================

HS <- createStyle(textDecoration = "bold", fgFill = "#1F4E78", fontColour = "#FFFFFF",
                  wrapText = TRUE, valign = "center")
theme_bod <- theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank(), legend.position = "top")
MEAS_LAB <- c(cases = "Morbidity: cases/yr (target pop)", deaths = "Mortality: deaths/yr", yld = "YLD/yr", yll = "YLL/yr",
              daly = "DALYs/yr", prev_rate = "Morbidity rate /100k (crude prevalence)", mort_rate = "Mortality rate /100k",
              daly_rate = "DALYs /100k", cfr = "Case fatality %", asr_prev = "Age-std morbidity /100k",
              asr_mort = "Age-std mortality /100k", paf = "PAF %")
SRC_LAB <- c(Unadjusted = "Unadjusted", M1_Facility = "M1 Facility", M2_Catchment = "M2 Catchment",
             M3_BedCapacity = "M3 Bed capacity", M1b_Level4_6 = "M1b Level 4-6", M5_MOH718 = "M5 MOH 718",
             Bayesian = "M7 Bayesian (median, 95% CrI)", Median_M1_M5 = "Median M1-M5 (min-max)",
             Claims_SHA3 = "Claims: SHA3 condition patients", Claims_SHA19 = "Claims: SHA-19 surgeries",
             Triangulated = "Triangulated (higher of M1b, M7)")
SRC_ORDER <- c("Triangulated", "Claims_SHA3", "Claims_SHA19", "Unadjusted", "M1_Facility", "M2_Catchment",
               "M3_BedCapacity", "M1b_Level4_6", "M5_MOH718", "Bayesian", "Median_M1_M5")
KEY_MEAS <- c("cases", "deaths", "daly", "prev_rate", "mort_rate", "cfr")
INTERVAL <- c(Bayesian = "95% credible interval (posterior)", Median_M1_M5 = "min-max of M1-M5",
              Triangulated = "95% interval of the selected source", Claims_SHA3 = "observed claims (no interval)",
              Claims_SHA19 = "observed claims (no interval)")

add_tab <- function(wb, name, df, width = 14, first_cols = 2) {
  addWorksheet(wb, name)
  if (nrow(df) == 0) { writeData(wb, name, "No data"); return(invisible()) }
  df <- as.data.frame(df)
  lc <- names(df)[vapply(df, is.list, logical(1))]
  if (length(lc)) { cat("  [add_tab]", name, "list columns flattened:", paste(head(lc, 5), collapse = ", "), "\n")
    for (cc in lc) df[[cc]] <- vapply(df[[cc]], function(z) if (length(z)) as.character(z[[1]]) else NA_character_, "") }
  for (cc in names(df)) if (!is.null(names(df[[cc]]))) df[[cc]] <- unname(df[[cc]])
  tryCatch(writeDataTable(wb, name, df, tableStyle = "TableStyleMedium2", headerStyle = HS, withFilter = TRUE),
           error = function(e) { cat("  [add_tab] failed on sheet", name, ":", conditionMessage(e), "\n");
             print(vapply(df, function(z) class(z)[1], "")[1:min(12, ncol(df))]); stop(e) })
  width <- rep_len(if (length(width) == 1) width else c(width, rep(tail(width, 1), ncol(df))), ncol(df))
  setColWidths(wb, name, seq_along(df), width)
  freezePane(wb, name, firstRow = TRUE, firstActiveCol = first_cols + 1)
  num <- which(vapply(df, is.numeric, logical(1)))
  if (length(num)) addStyle(wb, name, createStyle(numFmt = "#,##0"), rows = 2:(nrow(df) + 1),
                            cols = num, gridExpand = TRUE, stack = TRUE)
}
fmt_ci <- function(v, lo, hi, measure = "cases") {            # vectorised "value (lower - upper)"
  cnt <- measure %in% c("cases", "deaths", "yld", "yll", "daly")
  f <- function(z) ifelse(is.na(z), NA_character_,
                          ifelse(cnt, formatC(round(z), format = "f", digits = 0, big.mark = ","),
                                 formatC(z, format = "f", digits = 2, big.mark = ",")))
  ifelse(is.na(v), NA_character_, ifelse(is.na(lo), f(v), paste0(f(v), " (", f(lo), " - ", f(hi), ")")))
}

# compact table: one row per group (x keys); every measure for Unadjusted, Triangulated and
# the Bayesian method, each "value (lower - upper)"
compact <- function(long, lv, keys = character(0), sources = SRC_ORDER, measures = KEY_MEAS) {
  x <- long |> filter(level == lv, source %in% sources, measure %in% measures)
  cols <- as.vector(t(outer(measures, sources, function(m, s) paste0(MEAS_LAB[m], " - ", SRC_LAB[s]))))
  ts <- x |> filter(source == "Triangulated", measure %in% c("cases", "deaths")) |>
    transmute(gid, across(all_of(keys)), col = paste0("Triangulated source - ", if_else(measure == "cases", "morbidity", "mortality")),
              txt = SRC_LAB[tri_source])
  y <- x |> mutate(txt = fmt_ci(value, lo, hi, measure), col = paste0(MEAS_LAB[measure], " - ", SRC_LAB[source])) |>
    dplyr::select(gid, group_type, label, specialty, all_of(keys), col, txt, source, measure) |>
    bind_rows(ts)
  dup <- y |> count(gid, across(all_of(keys)), col) |> filter(n > 1)
  if (nrow(dup)) { cat("  [compact] duplicate cells at level", lv, ":", nrow(dup), "e.g.\n"); print(head(dup, 5)) }
  y |> dplyr::select(-source, -measure) |>
    pivot_wider(names_from = col, values_from = txt, values_fn = dplyr::first) |>
    dplyr::select(gid, group_type, label, specialty, all_of(keys), any_of(c("Triangulated source - morbidity",
                  "Triangulated source - mortality")), any_of(cols)) |>
    filter(!is.na(label))
}

# long numeric table: every source x measure with its interval and interval type
long_ci <- function(long, lv, keys = character(0)) {
  long |> filter(level == lv, measure %in% names(MEAS_LAB)) |>
    transmute(gid, group_type, label, specialty, across(all_of(keys)),
              method = SRC_LAB[source], measure = MEAS_LAB[measure], value, lower_95 = lo, upper_95 = hi,
              triangulated_from = SRC_LAB[tri_source],
              interval = coalesce(INTERVAL[source], "95% CI (exact Poisson / Clopper-Pearson / Fay-Feuer)")) |>
    arrange(gid, measure, method)
}

make_charts <- function(inp, bod, att, dir) {
  L <- bod$long; ch <- list()
  pick <- function(lv, src = c("Triangulated", "Bayesian")) L |> filter(level == lv, source %in% src)
  top <- pick("national") |> filter(group_type == "Intervention", measure == "daly")
  top_ids <- top |> filter(source == "Triangulated") |> slice_max(value, n = 25) |> pull(gid)
  ch$top_dalys <- top |> filter(gid %in% top_ids) |>
    mutate(label = fct_reorder(str_trunc(label, 55), value, .fun = max)) |>
    ggplot(aes(value, label, colour = source)) +
    geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.3, orientation = "y", position = position_dodge(0.6)) +
    geom_point(size = 2.2, position = position_dodge(0.6)) +
    scale_colour_manual(values = c(Triangulated = "#2a78b5", Bayesian = "#c8553d"), name = NULL) +
    scale_x_continuous(labels = comma) +
    labs(title = "Top 25 surgical interventions by DALYs per year",
         subtitle = "Triangulated = higher of M1b and M7 (bar: interval of selected source); Bayesian = INLA BYM2 posterior median (bar: 95% CrI)",
         x = "DALYs per year", y = NULL) + theme_bod
  spec <- pick("national") |> filter(group_type == "Specialty (deduplicated)", measure == "daly")
  ch$specialty <- spec |> mutate(label = fct_reorder(specialty, value, .fun = max)) |>
    ggplot(aes(value, label, fill = source)) +
    geom_col(position = position_dodge(0.8), width = 0.75) +
    geom_errorbar(aes(xmin = lo, xmax = hi), position = position_dodge(0.8), width = 0.25, orientation = "y", colour = "grey30") +
    scale_fill_manual(values = c(Triangulated = "#2a78b5", Bayesian = "#c8553d"), name = NULL) +
    scale_x_continuous(labels = comma) +
    labs(title = "DALYs per year by surgical specialty (conditions deduplicated within specialty)",
         x = "DALYs per year", y = NULL) + theme_bod
  ch$trend <- pick("year", c("Unadjusted", "Triangulated", "Bayesian")) |> filter(gid == "ALL", measure %in% c("cases", "deaths")) |>
    ggplot(aes(factor(Year), value, colour = source, group = source)) +
    geom_line(linewidth = 0.9) + geom_point() +
    geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15, na.rm = TRUE) +
    facet_wrap(~ MEAS_LAB[measure], scales = "free_y") + scale_y_continuous(labels = comma) +
    scale_colour_manual(values = c(Unadjusted = "grey50", Triangulated = "#2a78b5", Bayesian = "#c8553d"), name = NULL) +
    labs(title = "All surgical conditions: cases and deaths per year, 2022-2025",
         subtitle = "2022 is a partial year of tracker roll-out", x = NULL, y = NULL) + theme_bod
  ch$age_sex <- L |> filter(level == "age_band", gid == "ALL", measure == "daly", source == "Bayesian") |>
    bind_rows(L |> filter(level == "age_group", gid == "ALL", measure == "daly", source == "Triangulated", age_group != "Unknown") |>
                mutate(age_band = age_group)) |>
    filter(!is.na(rate_100k)) |>
    ggplot(aes(age_band, rate_100k, fill = source)) + geom_col(position = "dodge") +
    scale_fill_manual(values = c(Triangulated = "#2a78b5", Bayesian = "#c8553d"), name = NULL) +
    scale_y_continuous(labels = comma) +
    labs(title = "All surgical conditions: DALYs per 100,000 by age", x = "Age group / band", y = "DALYs per 100,000") +
    theme_bod + theme(axis.text.x = element_text(angle = 45, hjust = 1))
  ch$sex <- L |> filter(level == "sex", gid %in% c("ALL", grep("^S_", unique(L$gid), value = TRUE)),
                        measure == "daly", source == "Triangulated", gender %in% c("female", "male")) |>
    mutate(label = fct_reorder(str_remove(label, " conditions$"), rate_100k, .fun = max)) |>
    ggplot(aes(rate_100k, label, fill = str_to_title(gender))) + geom_col(position = "dodge", width = 0.75) +
    scale_fill_manual(values = c(Female = "#c8553d", Male = "#2a78b5"), name = NULL) + scale_x_continuous(labels = comma) +
    labs(title = "DALYs per 100,000 by sex (Triangulated)", x = "DALYs per 100,000", y = NULL) + theme_bod
  ch$keph <- L |> filter(level == "keph_level", gid == "ALL", measure == "cases", source == "Unadjusted") |>
    mutate(share = value / sum(value)) |>
    ggplot(aes(keph_level_name, share)) + geom_col(fill = "#2a78b5", width = 0.7) +
    scale_y_continuous(labels = percent) +
    labs(title = "Where tracker cases are reported: KEPH level of facility", x = NULL, y = "Share of cases") + theme_bod
  ch$monthly <- att$trk_month |> filter(year(month) %in% CFG$years) |>
    ggplot(aes(month, records, colour = mode)) + geom_line(linewidth = 0.9) +
    scale_colour_manual(values = c(Morbidity = "#2a78b5", Mortality = "#c8553d"), name = NULL) +
    scale_y_continuous(labels = comma) +
    labs(title = "Monthly tracker records for surgical conditions", subtitle = "Near-zero months are reporting gaps",
         x = NULL, y = "Records per month") + theme_bod

  # maps
  shp <- inp$shp |> left_join(inp$county_names, by = "ck")
  src_map <- if (any(L$source == "Bayesian")) "Bayesian" else "Triangulated"
  mdat <- L |> filter(level == "county", gid == "ALL", source == src_map) |>
    dplyr::select(county, measure, rate_100k)
  ch$map_all <- shp |> left_join(mdat, by = "county", relationship = "many-to-many") |>
    filter(!is.na(measure), measure %in% c("cases", "deaths", "daly")) |>
    mutate(measure = factor(MEAS_LAB[measure], levels = MEAS_LAB[c("cases", "deaths", "daly")])) |>
    ggplot() + geom_sf(aes(fill = rate_100k), colour = "white", linewidth = 0.1) +
    facet_wrap(~ measure) + scale_fill_viridis_c(option = "magma", direction = -1, labels = comma, name = "per 100,000") +
    labs(title = paste0("All surgical conditions by county, per 100,000 (", src_map, ")")) +
    theme_void(base_size = 11) + theme(plot.title = element_text(face = "bold"), legend.position = "right")
  sdat <- L |> filter(level == "county", group_type == "Specialty (deduplicated)", source == "Triangulated", measure == "daly")
  ch$map_specialty <- shp |> left_join(sdat |> dplyr::select(county, specialty, rate_100k), by = "county", relationship = "many-to-many") |>
    filter(!is.na(specialty)) |>
    ggplot() + geom_sf(aes(fill = rate_100k), colour = NA) + facet_wrap(~ specialty, ncol = 5) +
    scale_fill_viridis_c(option = "magma", direction = -1, labels = comma, name = "DALYs per 100,000") +
    labs(title = "DALYs per 100,000 by county and surgical specialty (Triangulated)") +
    theme_void(base_size = 9) + theme(plot.title = element_text(face = "bold"))
  fdat <- att$trk_county |> filter(gid == "ALL")
  ch$map_facilities <- shp |> left_join(fdat, by = "county") |>
    ggplot() + geom_sf(aes(fill = facilities), colour = "white", linewidth = 0.1) +
    scale_fill_viridis_c(option = "viridis", name = "Facilities") +
    labs(title = "Facilities reporting surgical conditions in the tracker, 2022-2025") +
    theme_void(base_size = 11) + theme(plot.title = element_text(face = "bold"))

  dims <- list(top_dalys = c(11, 9), specialty = c(10, 6), trend = c(10, 5), age_sex = c(10, 5.5), sex = c(10, 6),
               keph = c(8, 5), monthly = c(10, 5), map_all = c(12, 6), map_specialty = c(12, 9), map_facilities = c(7, 7))
  for (nm in names(ch)) ggsave(file.path(dir, paste0(nm, ".png")), ch[[nm]], width = dims[[nm]][1],
                               height = dims[[nm]][2], dpi = 150, bg = "white")
  dims
}

embed_charts <- function(wb, sheet, dir, dims, which) {
  addWorksheet(wb, sheet); r <- 1
  for (nm in which) {
    insertImage(wb, sheet, file.path(dir, paste0(nm, ".png")), startRow = r, startCol = 1,
                width = dims[[nm]][1] * 0.85, height = dims[[nm]][2] * 0.85, units = "in")
    r <- r + ceiling(dims[[nm]][2] * 0.85 * 5) + 2
  }
}

methodology <- function() tibble(Topic = c(
  "Purpose", "Outcomes", "Condition mapping", "Tracker data", "Methods 1-6", "Triangulated", "Method 7: Bayesian hierarchical",
  "Disability weights", "YLD", "YLL", "DALY", "Rates", "Disaggregation", "Groups", "SHA comparison",
  "SHA3 claims geography", "SHA-19 surgical claims", "KHIS aggregate", "Caveats", "Reproduce"),
  Explanation = c(
  "Burden of disease for the conditions treated by the 534 SHA surgical interventions, nationally and by county (location), sex, age, year and KEPH level, using seven methods (six tracker-weighting methods + Bayesian hierarchical model) compared with SHA claims.",
  "Morbidity (cases = target population) and mortality (deaths), each converted to YLD, YLL and DALYs.",
  "Condition/Disease, ICD-11, Description, Population in need and Target population per intervention: 'unique_interventions' sheet of exploded_surgeries_per_patient.xlsx. ICD-11 codes were verified against icd11_cleaned.xlsx.",
  "KHIS Morbidity & Mortality tracker 2022-2025 (Cache/dfs_df_clean.rds via master_cleaning.R). A record belongs to a condition when its Final_Code starts with a listed ICD-11 code. Cases = Morbidity records; deaths = Mortality/Bid/Unknown records.",
  "Unadjusted; M1 facility weights; M2 catchment-population weights; M3 bed-capacity weights; M1b Level 4-6 reporting weights; M5 MOH 718 reporting rate. Applied per county x KEPH x year x sex x age stratum exactly as in the disease scripts.",
  "Method 7 is the Bayesian hierarchical model (below). Triangulated = median of the five adjusted methods M1-M5 with min-max range. The median is used because M5 runs 3-4x higher than the others where MOH 718 reporting is low.",
  "INLA negative binomial, y ~ age band + sex + year + BYM2 county effect (GADM 4.1 adjacency), offset log(population), PC priors as in Bayesian_code.R; y = M1-adjusted tracker counts on the full county x age band x sex x year grid. 1,000 posterior samples give national/county/sex/age/year totals with 95% credible intervals. Fitted separately for cases and deaths; sets with <20 records are not modelled.",
  "GBD disability weights from the CEMA warehouse (latest of GBD 2023/2021/2019 rounds). Each condition is assigned the GBD health state of its main disabling consequence in Surgical_BoD/inputs/condition_dw_lookup.csv (editable; rows marked fallback need review).",
  "YLD = cases x DW x duration (duration 1 year by default = prevalence-based convention of the project scripts).",
  "YLL = deaths x remaining life expectancy at the age, sex, county and year of death (CEMA warehouse life table).",
  "DALY = YLD + YLL. For Bayesian estimates YLD and YLL are combined sample by sample.",
  "Per 100,000 of the matching population (national, county, sex, age, year), mean over 2022-2025.",
  "Values are annual averages (total 2022-2025 / 4) except year-level tables. KEPH level is the level of the reporting facility (no rate).",
  "Interventions sharing a condition (e.g. SICS and phaco cataract surgery) get the same burden - do not add interventions. Specialty and 'All surgical conditions' groups are deduplicated: each record counts once, with the DW of the most specific matching code.",
  "SHA patient episodes are annualised over the Oct 2024-Jul 2026 surgical claims window (22 months).",
  "SHA3.parquet (Mar-Dec 2025, mostly primary-care claims): distinct patients with the mapped ICD-11 codes by county, sub-county (facility-name match to KMHFL), facility, KEPH level and ownership. Shows where people with these conditions present to SHA-paying facilities, not surgical volume.",
  "Surgical claims (SHA-19) by county/facility need the full claims extract; place it at Surgical_BoD/inputs/sha19_surgical_claims.csv and re-run.",
  "No KHIS aggregate (MOH 705/706/717) surgical-condition dataset is available locally; the tracker is the facility source.",
  "Tracker covers inpatient attendance at reporting facilities (day-case procedures under-represented); 2022 partial; near-zero months are reporting gaps; mapping and DWs need clinical review.",
  "From the project root: Rscript Surgical_BoD/run_all.R (options --no-bayes, --no-workbook, --rebuild)."))

write_outputs <- function(inp, grp, dw, bod, att, cross = NULL) {
  od <- CFG$out_dir; stamp <- format(Sys.Date(), "%Y%m%d")
  cdir <- file.path(od, "charts"); dir.create(cdir, showWarnings = FALSE)
  L <- bod$long
  arrow::write_parquet(L, file.path(od, paste0("Surgical_BoD_long_", stamp, ".parquet")))
  dims <- make_charts(inp, bod, att, cdir)

  meta <- grp$groups |> left_join(inp$map |> dplyr::select(no, condition, icd, description, pop_in_need, target_pop,
                                                           sha_episodes), by = "no") |>
    left_join(dw |> dplyr::select(no, health_state, dw_mean, duration_years, gbd_round, dw_rule), by = "no") |>
    left_join(att$profile, by = "gid")

  # ---- national workbook ------------------------------------------------------
  wb <- createWorkbook()
  addWorksheet(wb, "Methodology"); writeData(wb, "Methodology", methodology(), headerStyle = HS)
  setColWidths(wb, "Methodology", 1:2, c(24, 140))
  embed_charts(wb, "Charts", cdir, dims, c("top_dalys", "specialty", "trend", "age_sex", "sex", "keph", "monthly"))
  nat <- compact(L, "national") |>
    left_join(meta |> dplyr::select(gid, condition, icd, health_state, dw_mean), by = "gid") |>
    relocate(condition, icd, health_state, dw_mean, .after = specialty)
  add_tab(wb, "National summary", nat, c(7, 22, 45, 20, 40, 22, 30, 8, rep(26, ncol(nat) - 8)), 3)
  add_tab(wb, "National all methods 95%", long_ci(L, "national"), c(7, 22, 45, 20, 26, 34, 14, 14, 14, 40), 3)
  if (any(grp$groups$group_type == "Condition")) {
    cond <- L |> filter(group_type == "Condition")
    add_tab(wb, "Conditions - 7 methods", compact(cond, "national", measures = c("cases", "deaths", "daly", "prev_rate", "cfr")),
            c(10, 12, 60, 20, rep(24, 60)), 3)
    add_tab(wb, "Conditions - all 95%", long_ci(cond, "national"), c(10, 12, 60, 20, 30, 34, 14, 14, 14, 40), 3)
    add_tab(wb, "Conditions by sex", compact(cond, "sex", "gender", measures = c("cases", "deaths")), 22, 4)
    add_tab(wb, "Conditions by county", compact(cond, "county", "county", measures = c("cases", "deaths")), 22, 4)
  }
  for (lv in c("year", "sex", "age_group", "age_band", "keph_level")) {
    keys <- setdiff(LEVELS[[lv]], character(0))
    add_tab(wb, paste("By", str_replace(lv, "_", " ")), compact(L, lv, keys), 22, 3 + length(keys))
  }
  add_tab(wb, "Disability weights", dw |> dplyr::select(no, intervention, health_state, lay_description, dw_mean,
                                                         dw_lower, dw_upper, gbd_round, duration_years, dw_rule), 20, 2)
  f_nat <- file.path(od, paste0("Surgical_BoD_National_", stamp, ".xlsx")); add_notes_tab(wb); saveWorkbook(wb, f_nat, overwrite = TRUE)

  # ---- county workbook --------------------------------------------------------
  wb <- createWorkbook()
  addWorksheet(wb, "Methodology"); writeData(wb, "Methodology", methodology(), headerStyle = HS)
  setColWidths(wb, "Methodology", 1:2, c(24, 140))
  embed_charts(wb, "Maps", cdir, dims, c("map_all", "map_specialty", "map_facilities"))
  agg_ids <- grp$groups$gid[grp$groups$group_type %in% c("Specialty (deduplicated)", "All surgical conditions (deduplicated)")]
  if (!is.null(cross)) add_tab(wb, "Age x Sex x County x Year", as_tibble(cross), 14, 8)
  add_tab(wb, "County - all & specialties", compact(L |> filter(gid %in% agg_ids), "county", "county"), 22, 5)
  add_tab(wb, "County - interventions", compact(L |> filter(!gid %in% agg_ids), "county", "county"), 22, 5)
  add_tab(wb, "County x sex", compact(L |> filter(gid %in% agg_ids), "county_sex", c("county", "gender")), 22, 6)
  add_tab(wb, "County x year", compact(L |> filter(gid %in% agg_ids), "county_year", c("county", "Year")), 22, 6)
  mat <- L |> filter(level == "county", source == "Triangulated", measure == "daly", county != "Unknown") |>
    dplyr::select(gid, group_type, label, county, rate_100k) |> mutate(rate_100k = round(rate_100k, 1)) |>
    pivot_wider(names_from = county, values_from = rate_100k)
  add_tab(wb, "DALY rate matrix", mat, 12, 3)
  f_cty <- file.path(od, paste0("Surgical_BoD_County_", stamp, ".xlsx")); add_notes_tab(wb); saveWorkbook(wb, f_cty, overwrite = TRUE)

  # ---- geography & utilisation workbook ---------------------------------------
  lab <- grp$groups |> dplyr::select(gid, group_type, label)
  wb <- createWorkbook()
  addWorksheet(wb, "Notes"); writeData(wb, "Notes", methodology() |> filter(Topic %in% c("Tracker data", "SHA3 claims geography",
                                                                                            "SHA-19 surgical claims", "KHIS aggregate", "Caveats")), headerStyle = HS)
  setColWidths(wb, "Notes", 1:2, c(24, 140))
  add_tab(wb, "Attendance profile", lab |> inner_join(att$profile, by = "gid"), 16, 3)
  add_tab(wb, "Tracker by county", lab |> inner_join(att$trk_county, by = "gid"), 16, 4)
  add_tab(wb, "Tracker by sub-county", lab |> inner_join(att$trk_subcounty, by = "gid"), 16, 5)
  add_tab(wb, "Tracker by facility", lab |> inner_join(att$trk_facility, by = "gid") |> arrange(gid, desc(admissions)), 16, 4)
  add_tab(wb, "Tracker county x year", lab |> inner_join(att$trk_year_county, by = "gid"), 16, 4)
  if (!is.null(att$sha)) {
    for (k in names(att$sha)) add_tab(wb, paste("SHA3", k), lab |> inner_join(as_tibble(att$sha[[k]]), by = "gid"), 16, 3)
  }
  if (!is.null(att$sha19)) {
    add_tab(wb, "SHA-19 by county", lab |> inner_join(att$sha19$county, by = "gid"), 16, 4)
    add_tab(wb, "SHA-19 by facility", lab |> inner_join(att$sha19$facility, by = "gid"), 16, 4)
  }
  f_geo <- file.path(od, paste0("Surgical_Geography_Utilisation_", stamp, ".xlsx")); add_notes_tab(wb, "Process steps"); saveWorkbook(wb, f_geo, overwrite = TRUE)

  cat("  saved:\n   ", f_nat, "\n   ", f_cty, "\n   ", f_geo, "\n    charts:", cdir, "\n")
  invisible(c(f_nat, f_cty, f_geo))
}
