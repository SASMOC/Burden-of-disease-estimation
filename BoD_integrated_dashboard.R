# =============================================================================
# BoD_integrated_dashboard.R  -  ONE script: data -> 8 methods -> county metrics
#                                -> GBD hierarchy -> short-term forecast -> dashboard
# =============================================================================
# Usage (RStudio):  source("BoD_integrated_dashboard.R")
# New data:         set CFG$new_data to a cleaned extract (same schema as
#                   Cache/dfs_df_clean.rds) and re-source; the store de-duplicates.
#
# WHAT IT DOES
#  1. Updates the record store and re-estimates every ICD-11 condition for every
#     county with SEVEN methods (engine: R/10_auto_update_bod.R):
#       Unadjusted, M1_Facility, M2_Catchment, M3_BedCapacity, M1b_Level4_6,
#       M5_MOH718, Bayesian (INLA BYM2).  The EIGHTH method, "Consensus", is the
#       median of the six adjusted methods, with their min-max as its range.
#  2. Metrics: cases, deaths, YLL, YLD, DALYs, prevalence / mortality / DALY rate
#     per 100,000 (annual averages over the estimation window), county + national.
#  3. Maps every ICD-11 condition onto the GBD 2023 cause hierarchy
#     (config/gbd2023_causes.csv, longest-prefix match) and rolls estimates up
#     through every level (condition -> cause -> level 3 -> level 2 -> level 1).
#  4. Integrates: tracker M&M records, MOH 718 reporting rates, facility weights,
#     CEMA population + life expectancy, disability weights, SHA claims, aggregated
#     utilisation, TB (KHIS aggregate), HIV programme data, KDHS 2022 and
#     mini-KDHS 2025-26 county covariates.
#  5. Forecasts cases / deaths / DALYs for the next five years by county for every
#     GBD cause (NB mixed model, KDHS 2022 + mKDHS 2025-26 covariates, two
#     covariate scenarios, parametric + drift uncertainty) and rolls draws up.
#  6. Writes a self-contained interactive dashboard: dashboard/index.html
# =============================================================================

CFG <- list(
  new_data      = NULL,            # e.g. readRDS("path/to/new_cleaned_extract.rds")
  n_years       = 4,               # estimation window = latest N complete years
  reuse_engine  = FALSE,           # TRUE = skip step 1 and rebuild dashboard from the cached county tables
  bayes         = "cache",         # "cache" = use stored fits (no refit) | "full" = refit all (hours, once)
                                   #  | "off" | character vector of 4-char codes to (re)fit
  forecast_h    = 2,               # years ahead: short, because the data cover only a few years
  n_draws       = 200,             # posterior-style draws for forecast intervals
  min_cases_fc  = 30,              # GBD causes with fewer adjusted cases/yr get a flat, wide forecast
  trend_damping = 0.8,             # "trend" scenario: annual covariate change decays by this factor
  kdhs_2022_t   = 2022.4,          # KDHS 2022 fieldwork mid-point (decimal year)
  mkdhs_t       = 2025.9,          # mini-KDHS 2025-26 fieldwork mid-point
  claims_path   = "claims data /SHA3.parquet",
  util_path     = "Aggregated_utilization_data_Jul2025-Jun2026-services.xlsx",
  out_dir       = "dashboard",
  workers       = max(1, parallel::detectCores() - 1)
)

if (exists("CFG_OVERRIDE")) CFG[names(CFG_OVERRIDE)] <- CFG_OVERRIDE   # (testing hook)

suppressMessages({
  library(tidyverse); library(data.table); library(sf); library(jsonlite)
})
source("R/00_setup.R"); source("R/01_helpers.R"); source("R/04_load_reference.R")
for (pk in c("INLA", "spdep")) suppressMessages(library(pk, character.only = TRUE))
source("R/10_auto_update_bod.R")
select <- dplyr::select; rename <- dplyr::rename; filter <- dplyr::filter   # (MASS / others mask these)

COUNT_M   <- c("cases", "deaths", "yll", "yld", "dalys")
ADJ_M     <- c("M1_Facility", "M2_Catchment", "M3_BedCapacity", "M1b_Level4_6", "M5_MOH718", "Bayesian")
# methods that enter the Consensus; M5_MOH718 is reported on its own but left out (national rates stand in for
# missing county reporting rates, which inflates its totals)
CONS_M    <- setdiff(ADJ_M, "M5_MOH718")
ALL_M     <- c("Unadjusted", "M1_Facility", "M2_Catchment", "M3_BedCapacity", "M1b_Level4_6",
               "M5_MOH718", "Bayesian", "Consensus", "Triangulated")
t_start <- Sys.time(); say <- function(...) cat(format(Sys.time(), "%H:%M:%S"), "|", ..., "\n")

# =============================================================================
# 1. UPDATE THE ENGINE (store -> 7 methods x condition x county) ---------------
# =============================================================================
say("1/8 engine: store, classical methods, Bayesian (", paste(CFG$bayes, collapse = ","), ")")
bayes_arg <- if (identical(CFG$bayes, "full")) list(bayes = TRUE) else
  if (identical(CFG$bayes, "off") || identical(CFG$bayes, "cache")) list(bayes = FALSE) else
    list(bayes = TRUE, bayes_only = CFG$bayes)
if (!(isTRUE(CFG$reuse_engine) && file.exists(BOD_COUNTY) && file.exists(BOD_REFSNAP))) nat <- do.call(update_bod, c(list(new_data = CFG$new_data, n_years = CFG$n_years,
                                  claims_path = CFG$claims_path,
                                  util_path = CFG$util_path), bayes_arg))
CT   <- readRDS(BOD_COUNTY); REF <- readRDS(BOD_REFSNAP); CYC <- readRDS(BOD_CY)
REF$names <- r_names(names(REF$names))   # current titles, incl. config/icd11_name_overrides.csv (the snapshot may predate an override)
years <- REF$years; counties <- CT$counties; NCO <- nrow(counties)
cnty_name <- setNames(counties$county, counties$ck)

# =============================================================================
# 2. EIGHTH METHOD: CONSENSUS (median of adjusted methods; range = min-max) ----
# =============================================================================
say("2/8 consensus method")
E <- as.data.table(CT$est)
for (m in paste0(COUNT_M, rep(c("_lo", "_hi"), each = length(COUNT_M)))) if (!m %in% names(E)) E[[m]] <- NA_real_
adj <- E[method %in% CONS_M]
cons <- adj[, {
  o <- list()
  for (m in COUNT_M) {
    v <- get(m)[method != "Bayesian"]   # Bayesian is fitted on the triangulated figures, so it is not part of their base
    ok <- !is.na(v)
    o[[m]]            <- if (any(ok)) median(v[ok]) else NA_real_
    o[[paste0(m, "_lo")]] <- if (any(ok)) min(v[ok]) else NA_real_
    o[[paste0(m, "_hi")]] <- if (any(ok)) max(v[ok]) else NA_real_
  }
  o }, by = .(cond, ck)][, method := "Consensus"]
E <- rbindlist(list(E, cons), use.names = TRUE, fill = TRUE)
# Bayesian rolled-up version uses the consensus of the classical methods for conditions with no Bayesian fit
bay_have <- unique(E[method == "Bayesian", .(cond, ck)])[, has_b := TRUE]
cl_cons <- E[method %in% setdiff(CONS_M, "Bayesian"), {
  o <- list(); for (m in COUNT_M) { v <- get(m); o[[m]] <- if (any(!is.na(v))) median(v, na.rm = TRUE) else NA_real_ }; o
}, by = .(cond, ck)][, method := "Bayesian"]
cl_cons <- merge(cl_cons, bay_have, by = c("cond", "ck"), all.x = TRUE)[is.na(has_b)][, has_b := NULL]
E <- rbindlist(list(E, cl_cons), use.names = TRUE, fill = TRUE)
E[, bayes_modelled := cond %in% unique(CT$est$cond[CT$est$method == "Bayesian"])]

# =============================================================================
# 3. GBD HIERARCHY: ICD-11 condition -> GBD cause -> parents --------------------
# =============================================================================
say("3/8 GBD 2023 hierarchy")
gbd <- read_csv("config/gbd2023_causes.csv", show_col_types = FALSE) |>
  mutate(icd11_prefixes = replace_na(icd11_prefixes, ""), id = row_number())
OFFICIAL <- "config/gbd2023_cause_hierarchy_official.csv"   # optional: cause_id, cause_name, level, parent
if (file.exists(OFFICIAL)) {                                 # official IHME list overrides names / adds causes
  off <- read_csv(OFFICIAL, show_col_types = FALSE)
  gbd <- off |> select(any_of(c("cause_id", "cause_name", "level", "parent"))) |>
    left_join(select(gbd, cause_name, icd11_prefixes), by = "cause_name") |>
    mutate(icd11_prefixes = replace_na(icd11_prefixes, ""), id = row_number())
  say("   official IHME hierarchy loaded:", nrow(gbd), "causes")
}
gbd <- gbd |> mutate(cause_key = paste0("g", id))
prefix_map <- gbd |> filter(icd11_prefixes != "") |>
  separate_rows(icd11_prefixes, sep = ";") |>
  transmute(prefix = str_to_lower(str_trim(icd11_prefixes)), unit = cause_key, level, order = id) |>
  arrange(order) |> distinct(prefix, .keep_all = TRUE)
conds_all <- sort(unique(E$cond))
map_cond <- function(cd) { h <- prefix_map[startsWith(cd, prefix_map$prefix), ]
  if (!nrow(h)) NA_character_ else h$unit[which.max(nchar(h$prefix))] }
cond_unit <- tibble(cond = conds_all, unit = vapply(conds_all, map_cond, ""))
# conditions outside every rule: kept, assigned to a catch-all so that nothing is lost
cond_unit$unit[is.na(cond_unit$unit)] <- "g_unmapped"
gbd <- bind_rows(gbd, tibble(cause_key = "g_unmapped", cause_name = "Unmapped ICD-11 conditions (review crosswalk)",
                             level = 3, parent = "Other non-communicable diseases", id = max(gbd$id) + 1, icd11_prefixes = ""))
gbd$parent_key <- gbd$cause_key[match(gbd$parent, gbd$cause_name)]
# ancestors of each node (self included)
anc <- function(k) { out <- k; p <- gbd$parent_key[match(k, gbd$cause_key)]
  while (!is.na(p)) { out <- c(out, p); p <- gbd$parent_key[match(p, gbd$cause_key)] }; out }
unit_nodes <- unique(cond_unit$unit)
node_map <- map_dfr(unit_nodes, \(u) tibble(unit = u, node = c(anc(u), "ALL")))
cond_node <- cond_unit |> inner_join(node_map, by = "unit", relationship = "many-to-many")
unmapped_share <- mean(cond_unit$unit == "g_unmapped")
say("   conditions:", nrow(cond_unit), "| causes with data:", length(unit_nodes) - ("g_unmapped" %in% unit_nodes),
    "| unmapped conditions:", sum(cond_unit$unit == "g_unmapped"))
write_csv(cond_unit |> left_join(select(gbd, unit = cause_key, gbd_cause = cause_name, level), by = "unit") |>
            mutate(condition = REF$names[cond]), "Outputs/gbd2023_icd11_mapping_audit.csv")

# roll-up helper: sums count metrics (and bounds) over descendants. YLD/DALY partial when DW missing.
roll <- function(dt, by_extra) {
  d <- merge(as.data.table(dt), as.data.table(cond_node), by = "cond", allow.cartesian = TRUE)
  cols <- intersect(names(d), c(COUNT_M, paste0(COUNT_M, "_lo"), paste0(COUNT_M, "_hi")))
  d[, c(lapply(.SD, function(v) if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE)),
        list(cases_dw = sum(cases[!is.na(yld)]))), by = c("node", by_extra), .SDcols = cols]
}
say("   rolling up all methods x counties through the hierarchy")
R_est <- roll(E, c("ck", "method"))
# Bayesian modelling coverage (share of cause cases from conditions with a true Bayesian fit)
bcov <- merge(E[method == "Consensus", .(cond, ck, cases)], as.data.table(cond_node), by = "cond", allow.cartesian = TRUE)
bmod <- unique(CT$est$cond[CT$est$method == "Bayesian"])
bcov <- bcov[, .(bayes_cov = sum(cases[cond %in% bmod]) / max(sum(cases), 1)), by = node]

# per-year consensus series (feeds the forecast)
cyc <- as.data.table(CYC)[method %in% setdiff(CONS_M, "Bayesian")]
cyc <- cyc[, .(cases = median(cases), deaths = median(deaths), yll = median(yll)), by = .(cond, ck, Year)]
yld_dw <- REF$dw[cyc$cond]; cyc[, `:=`(yld = cases * yld_dw)]
cyc_cond <- data.table::copy(cyc)      # condition x county x year (adjusted); used by the landing page
R_cy <- roll(cyc, c("ck", "Year"))

# =============================================================================
# 4. EXTERNAL SOURCES: claims, utilisation, TB, HIV (triangulation) -------------
# =============================================================================
say("4/8 external sources: claims, utilisation, TB (KHIS), HIV programme")
ext <- list(); tri_node <- NULL
tri <- tryCatch(read_csv("Outputs/bod_triangulation_claims.csv", show_col_types = FALSE), error = function(e) NULL)
if (!is.null(tri)) {
  tn <- tri |> mutate(cond = icd_code) |> inner_join(cond_node, by = "cond", relationship = "many-to-many") |>
    group_by(node) |> summarise(claims_patients = sum(claims_patients_annual, na.rm = TRUE),
                                util_patients = sum(util_patients_lower, na.rm = TRUE), .groups = "drop")
  tri_node <- tn
}
cause_key_of <- function(nm) gbd$cause_key[match(nm, gbd$cause_name)]
# TB: KHIS aggregate notified cases (all forms, new + relapse) by county, annualised over the window
tb <- tryCatch({
  x <- read_csv("TB_data_khis aggregate.csv", show_col_types = FALSE)
  col <- grep("^TCP-1 Number of notified cases of all forms", names(x), value = TRUE)[1]
  x |> mutate(ck = .ckey(str_remove(organisationunitname, " County")), Year = as.numeric(periodid)) |>
    filter(Year %in% years, !is.na(.data[[col]])) |> group_by(ck, Year) |> summarise(v = sum(.data[[col]], na.rm = TRUE), .groups = "drop") |>
    group_by(ck) |> summarise(v = mean(v), n = n(), .groups = "drop")
}, error = function(e) { say("   TB source skipped:", conditionMessage(e)); NULL })
if (!is.null(tb) && nrow(tb)) ext[[cause_key_of("Tuberculosis")]] <- list(
  label = "TB programme notifications (KHIS aggregate, all forms)", value = as.list(setNames(round(tb$v), tb$ck)),
  note = "Mean annual notified cases over the window years available in the KHIS aggregate extract.")
# TIBU case-based register (new + revisits = all registered): where a register exists it replaces the KHIS aggregate for that county
tibu_files <- list.files(pattern = "^DSTB_Register.*[.]xlsx$")
tibu <- tryCatch({
  if (!length(tibu_files)) stop("no register file")
  r <- data.table::rbindlist(lapply(tibu_files, function(f) data.table::as.data.table(readxl::read_excel(f, col_types = "text"))[, .(County, Year, tp = `Type of patient`)]))
  r <- r[!is.na(tp) & suppressWarnings(as.numeric(Year)) %in% years]   # every patient registered in the year: new + revisits (relapse, failure, retreatment, loss to follow-up, transfers in)
  r[, ck := .ckey(County)]
  r[, .(v = .N / length(unique(Year)), yrs = paste(sort(unique(Year)), collapse = "-")), by = ck]
}, error = function(e) { say("   TIBU register skipped:", conditionMessage(e)); NULL })
if (!is.null(tibu) && nrow(tibu)) {
  k_tb <- cause_key_of("Tuberculosis")
  if (is.null(ext[[k_tb]])) ext[[k_tb]] <- list(label = "TB programme notifications", value = list(), note = "")
  for (i in seq_len(nrow(tibu))) ext[[k_tb]]$value[[tibu$ck[i]]] <- round(tibu$v[i])
  ext[[k_tb]]$label <- "TB programme notifications (KHIS aggregate; TIBU register where available)"
  ext[[k_tb]]$note <- paste0(ext[[k_tb]]$note, " For ", paste(tibu$ck, collapse = ", "), " the TIBU case-based register is used instead (all patients registered: new plus revisits, mean per year over ", tibu$yrs[1], "). The Triangulated TB cases equal these programme counts.")
  say(sprintf("   TIBU register: %s %s per year", paste(tibu$ck, collapse = ", "), paste(round(tibu$v), collapse = ", ")))
}
# HIV: people currently on ART by county (KHIS MOH 731, monthly average of the latest year) share the
# national figure across counties. The EMR extract (40 counties, ~33,000 patients) is only a fallback.
source("R/23_hiv_on_art.R")
art <- tryCatch(bod_hiv_on_art(max(years)), error = function(e) { say("   HIV on ART skipped:", conditionMessage(e)); NULL })
if (!is.null(art) && nrow(art) >= 40) {
  hiv <- art
  ext[[cause_key_of("HIV/AIDS")]] <- list(
    label = sprintf("KHIS MOH 731: people currently on ART (%d monthly average)", max(years)), value = as.list(setNames(art$on_art, art$ck)),
    note = sprintf("People on antiretroviral treatment at facilities in each county, averaged over the months of %d (%s nationally). A count of people in care, not of new infections. It is used to share the national number of people living with HIV across counties. People are counted where they collect treatment, which can differ from where they live.", max(years), format(sum(art$on_art), big.mark = ",")))
  say(sprintf("   HIV on ART (KHIS MOH 731, %d): %s people, %d counties", max(years), format(sum(art$on_art), big.mark = ","), nrow(art)))
} else {
  hiv <- tryCatch(read_csv("HIV_data/county_hiv_burden.csv", show_col_types = FALSE) |> mutate(ck = .ckey(County)), error = function(e) NULL)
  if (!is.null(hiv)) ext[[cause_key_of("HIV/AIDS")]] <- list(
    label = "HIV programme (EMR): patients on register", value = as.list(setNames(hiv$Total_Cases, hiv$ck)),
    note = "Cumulative patients in the programme EMR extract (not an annual incidence). It covers only some facilities and counties, so it is a weak guide to where people with HIV live. Used only because the KHIS on-ART data were not available.")
  say("   WARNING: HIV county shares use the EMR extract (PLWHIV-data.csv not found or incomplete)")
}
# national anchors (people living with HIV, new infections a year) for the Triangulated figure
anc_tbl <- tryCatch(read_csv("config/triangulation_anchors.csv", show_col_types = FALSE), error = function(e) NULL)
anchors <- list()
if (!is.null(anc_tbl) && !is.null(hiv)) {
  k_hiv <- cause_key_of("HIV/AIDS"); a1 <- anc_tbl[anc_tbl$cause == "HIV/AIDS" & anc_tbl$measure == "living_with_hiv", ]
  a2 <- anc_tbl[anc_tbl$cause == "HIV/AIDS" & anc_tbl$measure == "new_infections_per_year", ]
  source("R/14_triangulate_floor.R")
  wts <- bod_anchor_weights(ext[[k_hiv]]$value, as.data.table(REF$popck))
  if (nrow(a1) == 1) anchors[["HIV/AIDS"]] <- list(node = k_hiv, target = a1$value, weights = wts, source = paste("National figure for people living with HIV, shared by", ext[[k_hiv]]$label))
  ext[[k_hiv]]$anchor <- list(living = if (nrow(a1)) a1$value else NULL, new = if (nrow(a2)) a2$value else NULL,
    source = paste(c(a1$source, a2$source), collapse = " | "),
    living_by_county = as.list(setNames(round(wts / sum(wts) * (if (nrow(a1)) a1$value else 0)), names(wts))),
    new_by_county = as.list(setNames(round(wts / sum(wts) * (if (nrow(a2)) a2$value else 0)), names(wts))))
  dir.create("Outputs", showWarnings = FALSE)
  data.table::fwrite(data.table::data.table(county_key = names(wts), county_source = unlist(ext[[k_hiv]]$value)[names(wts)],
    share_weight = round(wts, 1), people_living_with_hiv = unlist(ext[[k_hiv]]$anchor$living_by_county), new_infections_per_year = unlist(ext[[k_hiv]]$anchor$new_by_county)),
    "Outputs/bod_hiv_anchor_by_county.csv")
}

# KNBS / CRVS: registered deaths by cause (national, facility + community) and county registration completeness
knbs <- tryCatch({
  kd <- data.table::fread("Causes of death in kenya.csv", select = c("cause_of_death", "year", "deaths", "reported"))
  offn <- data.table::fread("config/knbs_deaths_national.csv")   # official registered and expected deaths
  kd[, `:=`(lab = str_to_lower(str_squish(cause_of_death)), deaths = suppressWarnings(as.numeric(gsub(",", "", deaths))))]
  # the cause file counts community deaths twice in some years: scale them back to the official community total
  for (y in unique(kd$year)) {
    i <- which(kd$year == y & tolower(kd$reported) == "community"); official <- offn$community[offn$year == y]
    if (length(i) && length(official) && sum(kd$deaths[i], na.rm = TRUE) > 1.5 * official) {
      say(sprintf("   KNBS %d community deaths %s in the cause file, %s official: scaled to official", y, format(sum(kd$deaths[i], na.rm = TRUE), big.mark = ","), format(official, big.mark = ",")))
      kd$deaths[i] <- kd$deaths[i] * official / sum(kd$deaths[i], na.rm = TRUE)
    }
  }
  kmap <- read_csv("config/knbs_cause_map.csv", show_col_types = FALSE)
  kmap$key <- gbd$cause_key[match(kmap$cause_name, gbd$cause_name)]
  if (any(is.na(kmap$key))) say("   KNBS map: unmatched GBD names ->", paste(kmap$cause_name[is.na(kmap$key)], collapse = "; "))
  kmap <- kmap[!is.na(kmap$key), ]
  kd$key <- NA_character_
  for (i in seq_len(nrow(kmap))) kd$key[is.na(kd$key) & grepl(kmap$pattern[i], kd$lab)] <- kmap$key[i]
  ky <- intersect(sort(unique(kd$year)), years); if (!length(ky)) ky <- tail(sort(unique(kd$year)), 2)
  # only the cause SHARES come from the cause file; the totals are the official ones
  oy <- offn[year %in% years]; if (!nrow(oy)) oy <- tail(offn[order(year)], 2)
  tot_all <- mean(oy$registered)
  file_total <- kd[year %in% ky, sum(deaths, na.rm = TRUE)]
  kdw <- kd[year %in% ky & !is.na(key), .(d = sum(deaths, na.rm = TRUE) / file_total * tot_all), by = key]
  comp <- readRDS("Cache/knbs_county_completeness_2024.rds")
  comp_nat <- sum(oy$registered) / sum(oy$expected)
  rolled <- list()                      # a label counts for its own cause and every ancestor
  for (i in seq_len(nrow(kdw))) for (a in anc(kdw$key[i])) rolled[[a]] <- (if (is.null(rolled[[a]])) 0 else rolled[[a]]) + kdw$d[i]
  rolled[["ALL"]] <- tot_all
  say(sprintf("   KNBS CRVS: %d records mapped to %d GBD causes | years %s | national completeness %.0f%%",
              sum(!is.na(kd$key[kd$year %in% ky])), nrow(kdw), paste(ky, collapse = ","), 100 * comp_nat))
  list(years = ky, completeness = round(comp_nat, 3),
       counties = lapply(seq_len(nrow(comp)), \(i) list(name = comp$county[i], registered = comp$registered[i],
                                                       expected = comp$expected[i], pct = comp$completeness[i])),
       nodes = lapply(rolled, \(v) list(raw = round(v), adj = round(v / comp_nat))),
       note = "Cause shares come from registered deaths by cause (CRVS); totals are the official registered deaths (KNBS Statistical Abstract 2026, mean of the years). 'Adjusted' divides by official national completeness (registered / expected deaths), which assumes unregistered deaths have the same causes. Cause labels are coarse (e.g. Cancer, Other causes), so only broad causes compare cleanly.")
}, error = function(e) { say("   KNBS source skipped:", conditionMessage(e)); NULL })

# ---- Triangulated figure: Consensus, raised wherever another source is higher ----
say("   triangulated figure (higher of Consensus and external sources; programme counts and national anchors set)")
source("R/14_triangulate_floor.R")
programme <- list()
for (nm in "Tuberculosis") { k <- cause_key_of(nm)     # HIV is set by the national anchors below, not by its register counts
  if (!is.null(ext[[k]])) programme[[nm]] <- list(node = k, value = ext[[k]]$value, source = if (!is.null(tibu) && nrow(tibu)) "TB notifications (TIBU register where available)" else "TB notifications") }
# other programme-specific aggregates (malaria, asthma, diabetes, hypertension, epilepsy, ...): county counts set the cases (config/programme_sources.csv)
source("R/16_programme_sources.R")
prog_extra <- bod_programme_sources(years, .ckey, cause_key_of)
for (nm in names(prog_extra)) if (is.null(programme[[nm]])) programme[[nm]] <- prog_extra[[nm]]
# national figures with an interval (e.g. diabetes, IDF 2024): national total set, shared to counties by the programme counts
if (!is.null(anc_tbl)) for (cs in unique(anc_tbl$cause[anc_tbl$measure == "cases_per_year"])) {
  a0 <- anc_tbl[anc_tbl$cause == cs & anc_tbl$measure == "cases_per_year", ]
  lo <- anc_tbl$value[anc_tbl$cause == cs & anc_tbl$measure == "cases_per_year_lower"]; hi <- anc_tbl$value[anc_tbl$cause == cs & anc_tbl$measure == "cases_per_year_upper"]
  pv <- prog_extra[[cs]]$value
  if (!is.null(pv) && nrow(a0) == 1) anchors[[cs]] <- list(node = cause_key_of(cs), target = a0$value, lo = if (length(lo)) lo[1] else NULL, hi = if (length(hi)) hi[1] else NULL,
    weights = bod_anchor_weights(pv, as.data.table(REF$popck)), source = a0$source)
}
say(sprintf("   programme sources set: %s", paste0(names(prog_extra), " (", vapply(prog_extra, function(p) p$counties, 1L), " counties)", collapse = ", ")))
floors <- tryCatch(bod_floor_sources(years, .ckey), error = function(e) { say("   floor sources skipped:", conditionMessage(e)); list() })
say(sprintf("   raise-only county sources: %d", length(floors)))
nrb <- function(x) sub("^nairobicity$", "nairobi", .ckey(x))
county_share <- tryCatch({ cp <- readRDS("Cache/knbs_county_completeness_2024.rds"); setNames(cp$expected, nrb(cp$county)) }, error = function(e) NULL)
# no county may fall below the deaths registered there (mean of the years)
county_min <- tryCatch({ r <- data.table::fread("config/knbs_registered_deaths_county.csv")[year %in% years, .(d = mean(registered)), by = county]; setNames(r$d, nrb(r$county)) }, error = function(e) NULL)
stopifnot(all(names(county_min) %in% REF$popck$ck), all(names(county_share) %in% REF$popck$ck))
excl <- tryCatch(data.table::fread("config/triangulation_exclusions.csv"), error = function(e) NULL)
if (!is.null(excl) && !is.null(tri)) {
  tri$util_patients_lower[tri$icd_code %in% excl$icd_code[excl$source == "utilisation"]] <- 0
  say("   utilisation figures excluded as implausible:", paste(excl$icd_code[excl$source == "utilisation"], collapse = ", "))
}
claims_cells <- tryCatch(bod_claims_data()$cells, error = function(e) { say("   claims by county skipped:", conditionMessage(e)); NULL })
# the vital statistics give cancer deaths as one group ("Cancer"): shared to the cancer types in
# proportion to the deaths recorded in the tracker; benign and in situ neoplasms take none of them
floor_nodes <- if (is.null(knbs)) list() else knbs$nodes
neo <- gbd$cause_key[match("Neoplasms", gbd$cause_name)]
if (!is.null(floor_nodes[[neo]])) {
  types <- gbd$cause_key[gbd$parent %in% "Neoplasms" & gbd$cause_name != "Other neoplasms"]
  td <- merge(as.data.table(cond_node)[node %in% types], E[method == "Unadjusted", .(d = sum(deaths, na.rm = TRUE)), by = cond], by = "cond")[, .(d = sum(d)), by = node][d > 0]
  if (nrow(td)) {
    target <- floor_nodes[[neo]]$adj; floor_nodes[[neo]] <- NULL
    for (i in seq_len(nrow(td))) floor_nodes[[td$node[i]]] <- list(adj = target * td$d[i] / sum(td$d))
    fwrite(td[, .(cancer = gbd$cause_name[match(node, gbd$cause_key)], tracker_deaths = d, share = d / sum(d), vital_statistics_deaths = round(target * d / sum(d)))][order(-share)], "Outputs/bod_cancer_death_split.csv")
    say(sprintf("   KNBS cancer deaths (%s) shared to %d cancer types by tracker deaths", format(round(target), big.mark = ","), nrow(td)))
  }
}
TF <- bod_triangulate_floor(E, tri, programme, floor_nodes, as.data.frame(cond_node), gbd, as.data.table(REF$popck),
                            claims_cells = claims_cells, dw = REF$dw, anchors = anchors, floors = floors, county_share = county_share, county_min = county_min)
E <- rbindlist(list(E, TF$est), use.names = TRUE, fill = TRUE)
# triangulated cases and deaths are used by the adjusted methods (Unadjusted stays as recorded)
source("R/26_align_methods.R")
cons_before <- E[method == "Consensus", .(cond, ck, cases, deaths, yll)]
aligned <- bod_programme_pairs(TF$est, cons_before, programme, anchors, floors, as.data.table(cond_node))
E <- bod_align_county(E, aligned, REF$dw)
saveRDS(as.data.frame(aligned[, .(cond, ck, cases, deaths)]), "Cache/bayes_targets.rds")
cyc <- bod_align_years(cyc, aligned, years, REF$dw); cyc_cond <- data.table::copy(cyc)
CYC <- bod_align_years(CYC, aligned, years, REF$dw)
R_cy <- roll(cyc, c("ck", "Year"))
R_est <- roll(E, c("ck", "method"))
bcov <- merge(E[method == "Consensus", .(cond, ck, cases)], as.data.table(cond_node), by = "cond", allow.cartesian = TRUE)
bcov <- bcov[, .(bayes_cov = sum(cases[cond %in% bmod]) / max(sum(cases), 1)), by = node]
say(sprintf("   triangulated figures carried into the adjusted methods: %d conditions, %d condition-county pairs", uniqueN(aligned$cond), nrow(aligned)))
fwrite(TF$log[, name := fifelse(level == "condition", unname(REF$names[id]), fifelse(startsWith(level, "code group"), source, gbd$cause_name[match(id, gbd$cause_key)]))], "Outputs/bod_triangulation_applied.csv")
tt <- E[method %in% c("Consensus", "Triangulated"), .(cases = sum(cases, na.rm = TRUE), deaths = sum(deaths, na.rm = TRUE)), by = method]
say(sprintf("   Consensus -> Triangulated: cases %s -> %s | deaths %s -> %s", format(round(tt$cases[tt$method == "Consensus"]), big.mark = ","), format(round(tt$cases[tt$method == "Triangulated"]), big.mark = ","),
    format(round(tt$deaths[tt$method == "Consensus"]), big.mark = ","), format(round(tt$deaths[tt$method == "Triangulated"]), big.mark = ",")))

# =============================================================================
# 5. COVARIATES: KDHS 2022 + mini-KDHS 2025-26 (county) ------------------------
# =============================================================================
say("5/8 covariates: KDHS 2022 and mini-KDHS 2025-26")
fixck <- function(x) .ckey(str_replace_all(enc2utf8(x), "[’‘']", "") |> str_replace("Nairobi City", "Nairobi"))
k22 <- read_csv("SAE/Kenya_Admin_1_cov_template.csv", show_col_types = FALSE) |>
  transmute(ck = fixck(admin1.name), edu22 = education_yrs, anc22 = fourplus_ANC, acc22 = access_to_facility_difficulties, fdel22 = facility_delivery)
mk <- read_csv("khis-vs-mkdhs-comparison/MKDHS_2025-26_appendixB_all_indicators.csv", show_col_types = FALSE)
mk <- mk |> filter(Indicator %in% c("4+ ANC visits", "Delivered in a health facility (live births)",
                                    "Fully vaccinated according to national schedule (12-23 months)",
                                    "Secondary education or higher", "Mobile phone ownership")) |>
  distinct(Geography, Indicator, .keep_all = TRUE) |>
  transmute(ck = fixck(Geography), ind = Indicator, v = Value) |>
  pivot_wider(names_from = ind, values_from = v) |>
  rename(anc25 = `4+ ANC visits`, fdel25 = `Delivered in a health facility (live births)`,
         vacc25 = `Fully vaccinated according to national schedule (12-23 months)`,
         sec25 = `Secondary education or higher`, phone25 = `Mobile phone ownership`)
COV <- tibble(ck = counties$ck) |> left_join(k22, by = "ck") |> left_join(mk, by = "ck")
for (v in c("edu22", "anc22", "acc22", "fdel22", "anc25", "fdel25")) COV[[v]][is.na(COV[[v]])] <- mean(COV[[v]], na.rm = TRUE)
say("   counties with KDHS 2022:", sum(counties$ck %in% k22$ck), "| mKDHS 2025-26:", sum(counties$ck %in% mk$ck))
ti <- CFG$kdhs_2022_t; tm <- CFG$mkdhs_t
cov_at <- function(t, scenario) {          # county x 4 covariates at decimal year t
  w <- function(a, b, slope_ok = TRUE) {
    s <- (b - a) / (tm - ti)
    if (t <= tm) a + s * (t - ti)
    else if (scenario == "frozen") b
    else b + s * sum(CFG$trend_damping^seq_len(ceiling(t - tm)))   # damped continuation
  }
  tibble(ck = COV$ck,
         anc   = pmin(pmax(map2_dbl(COV$anc22, COV$anc25, w), 0), 1),
         fdel  = pmin(pmax(map2_dbl(COV$fdel22, COV$fdel25, w), 0), 1),
         edu   = COV$edu22, acc = COV$acc22)
}

# =============================================================================
# 6. FORECAST (CFG$forecast_h years ahead) by county for every GBD cause --------------------------
# =============================================================================
say("6/8 forecast", max(years) + 1, "-", max(years) + CFG$forecast_h)
fyears <- max(years) + seq_len(CFG$forecast_h); H <- CFG$forecast_h; S <- CFG$n_draws
# population by county-year: KNBS projections for the estimation years and the forecast years
popck <- as.data.table(REF$popck)
pop_proj <- function(ck_) { yy <- c(years, fyears); p <- popck[ck == ck_]; v <- p$population[match(yy, p$Year)]
  if (anyNA(v)) stop("KNBS projected population missing for ", ck_, " in ", paste(yy[is.na(v)], collapse = ", "))
  setNames(v, yy) }
POP <- t(sapply(counties$ck, pop_proj)); colnames(POP) <- c(years, fyears)
cov_hist <- map(years, \(y) cov_at(y + 0.5, "frozen"))
cov_fc <- list(frozen = map(fyears, \(y) cov_at(y + 0.5, "frozen")), trend = map(fyears, \(y) cov_at(y + 0.5, "trend")))
cov_all <- bind_rows(cov_hist |> map(\(d) select(d, anc, fdel, edu, acc)), cov_fc$frozen |> map(\(d) select(d, anc, fdel, edu, acc)),
                     cov_fc$trend |> map(\(d) select(d, anc, fdel, edu, acc)))
zmu <- colMeans(cov_all); zsd <- apply(cov_all, 2, sd); zsd[zsd == 0] <- 1
zscore <- function(d) as.matrix(sweep(sweep(select(d, anc, fdel, edu, acc), 2, zmu), 2, zsd, "/"))
suppressMessages(library(glmmTMB)); suppressMessages(library(MASS, exclude = "select"))
# Years with a tracker volume below 60% of the typical year (roll-out years) are excluded from the trend fit
yr_vol <- cyc[, .(v = sum(cases)), by = Year][order(Year)]
fit_years <- yr_vol$Year[yr_vol$v >= 0.6 * median(yr_vol$v)]; if (length(fit_years) < 2) fit_years <- years
say("   trend fitted on years:", paste(fit_years, collapse = ", "), "(roll-out years excluded)")
PHI <- 0.85                                           # damping of the fitted time trend over the horizon
fc_unit <- function(u, series) {
  # series: ck, Year, cases, deaths, yll, yld  (consensus, this unit)
  ser <- merge(CJ(ck = counties$ck, Year = years), series, by = c("ck", "Year"), all.x = TRUE)
  for (m in c("cases", "deaths", "yll", "yld")) ser[[m]][is.na(ser[[m]])] <- 0
  nfit <- length(fit_years)
  base_c <- ser[Year %in% fit_years, .(cases = sum(cases), deaths = sum(deaths), yll = sum(yll), yld = sum(yld)), by = ck]
  nat_cfr <- sum(base_c$deaths) / max(sum(base_c$cases), 1); nat_ypd <- sum(base_c$yll) / max(sum(base_c$deaths), 1e-9)
  cfr <- ifelse(base_c$cases > 0, base_c$deaths / base_c$cases, nat_cfr)[match(counties$ck, base_c$ck)]
  ypd <- ifelse(base_c$deaths > 0, base_c$yll / base_c$deaths, nat_ypd)[match(counties$ck, base_c$ck)]
  dwe <- sum(base_c$yld) / max(sum(base_c$cases), 1e-9); dw_cov <- sum(ser$cases[ser$yld > 0 & ser$Year %in% fit_years]) / max(sum(ser$cases[ser$Year %in% fit_years]), 1e-9)
  ypd[is.na(ypd)] <- 0; cfr[is.na(cfr)] <- 0
  tot <- sum(ser$cases[ser$Year %in% fit_years]) / nfit
  Xh <- do.call(rbind, lapply(seq_along(years), \(i) zscore(cov_hist[[i]])))
  dat <- data.frame(ck = rep(counties$ck, length(years)), Year = rep(years, each = NCO))
  dat$y <- round(ser$cases[match(paste(dat$ck, dat$Year), paste(ser$ck, ser$Year))])
  dat$pop <- as.vector(POP[, as.character(years)]); dat$yr <- dat$Year - mean(fit_years)
  dat[, c("anc", "fdel", "edu", "acc")] <- Xh
  dat <- dat[dat$Year %in% fit_years, ]
  fit <- NULL; mode <- "covariate NB mixed model"
  if (tot >= CFG$min_cases_fc && sum(dat$y > 0) > 20)
    fit <- tryCatch(suppressWarnings(glmmTMB(y ~ yr + anc + fdel + edu + acc + offset(log(pop)) + (1 | ck),
                                              family = nbinom2, data = dat)), error = function(e) NULL)
  if (!is.null(fit) && (is.na(sigma(fit)) || any(!is.finite(fixef(fit)$cond)))) fit <- NULL
  draws <- array(NA_real_, c(NCO, H, S, 2)); coefs <- NULL
  set.seed(1000 + match(u, gbd$cause_key))
  if (!is.null(fit)) {
    b <- fixef(fit)$cond; V <- vcov(fit)$cond
    if (any(!is.finite(V))) V <- diag(abs(b) * 0.1 + 1e-3)
    B <- MASS::mvrnorm(S, b, V)
    B[, 2] <- pmax(pmin(B[, 2], 0.15), -0.15); B[, -c(1, 2)] <- pmax(pmin(B[, -c(1, 2), drop = FALSE], 1.5), -1.5)
    re <- ranef(fit, condVar = TRUE)$cond$ck; ru <- re[match(counties$ck, rownames(re)), 1]
    cv <- attr(re, "condVar"); rse <- if (is.null(cv)) rep(sd(ru, na.rm = TRUE), NCO) else sqrt(cv[1, 1, match(counties$ck, rownames(re))])
    ru[is.na(ru)] <- 0; rse[is.na(rse)] <- 0
    Ym <- matrix(dat$y, NCO, nfit); d1 <- log(Ym[, -1, drop = FALSE] + 1) - log(Ym[, -nfit, drop = FALSE] + 1); tau0 <- sd(d1)
    tau <- sqrt(max(tau0^2 - mean(1 / (Ym[, -1, drop = FALSE] + 1)) * 2, 0.0004))
    U <- ru + matrix(rnorm(NCO * S), NCO, S) * rse                        # county effect draws
    for (sc in 1:2) for (h in 1:H) {
      Xf <- cbind(1, yr = (max(years) - mean(fit_years)) + sum(PHI^seq_len(h)), zscore(cov_fc[[c("frozen", "trend")[sc]]][[h]]))
      eta <- Xf %*% t(B)                                                # NCO x S
      drift <- matrix(rnorm(NCO * S, 0, tau * sqrt(h)), NCO, S)
      draws[, h, , sc] <- exp(eta + U + drift) * POP[, as.character(fyears[h])]
    }
    cf <- t(sapply(2:6, \(j) { e <- B[, j]; c(irr = exp(b[j]), lo = exp(quantile(e, .025)), hi = exp(quantile(e, .975))) }))
    coefs <- setNames(split(round(cf, 3), row(cf)), c("trend", "anc4", "fdel", "edu", "acc"))
  }
  flat <- function() { d <- array(NA_real_, c(NCO, H, S, 2))
    for (sc in 1:2) for (h in 1:H) {
      m <- base_c$cases[match(counties$ck, base_c$ck)] / nfit
      se <- 0.25 + 0.05 * h
      d[, h, , sc] <- m * exp(matrix(rnorm(NCO * S, -se^2 / 2, se), NCO, S)) * (POP[, as.character(fyears[h])] / POP[, as.character(max(years))])
    }; d }
  base_nat <- sum(base_c$cases) / nfit
  if (!is.null(fit)) {                           # plausibility guard: national level in the last forecast year within 0.33x-3x of the window mean
    r5 <- apply(draws[, H, , , drop = FALSE], c(3, 4), sum); r5 <- apply(r5, 2, median) / max(base_nat, 1e-9)
    if (any(!is.finite(r5)) || any(r5 > 3) || any(r5 < 0.33)) { fit <- NULL; coefs <- NULL; mode <- "flat at window mean (covariate fit rejected as implausible)" }
  }
  if (is.null(fit)) { if (mode == "covariate NB mixed model") mode <- "flat at window mean (sparse)"; draws <- flat() }
  cases <- draws
  deaths <- sweep(cases, 1, cfr, "*")
  yll <- sweep(deaths, 1, ypd, "*")
  yld <- cases * dwe
  dalys <- if (dw_cov > 0) yld + yll else array(NA_real_, dim(cases))
  list(u = u, cases = cases, deaths = deaths, dalys = dalys, coefs = coefs, mode = mode, tot = tot,
       hist = ser[, .(ck, Year, cases)])
}

cause_series <- split(R_cy, R_cy$node)
unit_list <- setdiff(unique(cond_unit$unit), character(0))
acc <- list()                                   # accumulators for every node (draws summed over descendants)
summarise_draws <- function(a) {                # a: NCO x H x S x 2 -> est/lo/hi (county) and national
  est <- apply(a, c(1, 2, 4), median, na.rm = TRUE); lo <- apply(a, c(1, 2, 4), quantile, 0.025, na.rm = TRUE)
  hi <- apply(a, c(1, 2, 4), quantile, 0.975, na.rm = TRUE)
  na <- apply(a, c(2, 3, 4), sum); n_est <- apply(na, c(1, 3), median); n_lo <- apply(na, c(1, 3), quantile, 0.025); n_hi <- apply(na, c(1, 3), quantile, 0.975)
  list(est = est, lo = lo, hi = hi, n_est = n_est, n_lo = n_lo, n_hi = n_hi)
}
FC <- list(); FC_COEF <- list(); FC_MODE <- list()
chunks <- split(unit_list, ceiling(seq_along(unit_list) / (CFG$workers * 2)))
for (ch in chunks) {
  res <- parallel::mclapply(ch, \(u) {
    s <- R_cy[node == u][, .(ck, Year, cases, deaths, yll, yld = fifelse(is.na(yld), 0, yld))]
    if (!nrow(s)) return(NULL)
    tryCatch(fc_unit(u, s), error = function(e) { message("[forecast] ", u, ": ", conditionMessage(e)); NULL })
  }, mc.cores = CFG$workers, mc.preschedule = FALSE)
  for (r_ in res) { if (is.null(r_) || !is.list(r_)) next
    u <- r_$u
    for (nd in c(anc(u), "ALL")) {
      if (is.null(acc[[nd]])) acc[[nd]] <- list(cases = 0, deaths = 0, dalys = 0)
      acc[[nd]]$cases <- acc[[nd]]$cases + r_$cases; acc[[nd]]$deaths <- acc[[nd]]$deaths + r_$deaths
      acc[[nd]]$dalys <- acc[[nd]]$dalys + ifelse(is.na(r_$dalys), 0, r_$dalys)
    }
    FC_COEF[[u]] <- r_$coefs; FC_MODE[[u]] <- r_$mode
  }
  say("   forecast chunk done:", length(FC_MODE), "causes modelled")
}
for (nd in names(acc)) FC[[nd]] <- lapply(acc[[nd]], summarise_draws)

# =============================================================================
# 7. BUILD DASHBOARD PAYLOAD ---------------------------------------------------
# =============================================================================
say("7/8 dashboard payload")
rn <- function(x) { x <- signif(x, 4); x[!is.finite(x)] <- NA; x }
avgpop <- REF$avg_pop_ck[counties$ck]
nodes <- c(gbd$cause_key[gbd$cause_key %in% R_est$node], "ALL")
meta_nodes <- gbd |> filter(cause_key %in% nodes) |>
  transmute(id = cause_key, name = cause_name, level, parent = ifelse(level == 1, "ALL", parent_key)) |>
  bind_rows(tibble(id = "ALL", name = "All conditions (tracker-recorded)", level = 0L, parent = NA_character_))
# path labels for the L1 > L2 > L3 breadcrumb
meta_nodes$path <- vapply(meta_nodes$id, \(k) if (k == "ALL") "All" else paste(rev(gbd$cause_name[match(anc(k), gbd$cause_key)]), collapse = " > "), "")
leafflag <- !(meta_nodes$id %in% meta_nodes$parent)
say("   forecast models:", paste(names(table(unlist(FC_MODE))), table(unlist(FC_MODE)), collapse = " | "))
meta_nodes$leaf <- leafflag
meta_nodes <- left_join(meta_nodes, tibble(id = names(FC_MODE), fmode = unlist(FC_MODE)), by = "id")
meta_nodes <- left_join(meta_nodes, as_tibble(bcov) |> rename(id = node), by = "id")
dwcov <- R_est[method == "Consensus", .(cases = sum(cases), cases_dw = sum(cases_dw)), by = node][, .(id = node, dw_cov = round(cases_dw / pmax(cases, 1e-9), 3))]
meta_nodes <- left_join(meta_nodes, dwcov, by = "id")

say("   step7: est_json <- list()")
est_json <- list()
R_est[, ckf := match(ck, counties$ck)]
setorder(R_est, node, method, ckf)
for (nd in nodes) {
  sub <- R_est[node == nd]; o <- list()
  for (m in ALL_M) {
    s <- sub[method == m]; if (!nrow(s)) next
    v <- s[match(counties$ck, ck)]
    z <- list(c = rn(v$cases), d = rn(v$deaths), y = rn(v$yll), l = rn(v$yld), a = rn(v$dalys))
    if (m %in% c("Consensus", "Bayesian", "M1_Facility")) {
      z$cl <- rn(v$cases_lo); z$ch <- rn(v$cases_hi); z$al <- rn(v$dalys_lo); z$ah <- rn(v$dalys_hi)
      z$dl <- rn(v$deaths_lo); z$dh <- rn(v$deaths_hi)
    }
    o[[m]] <- z
  }
  est_json[[nd]] <- o
}
say("   step7: # per-year history")
# per-year history (consensus cases/deaths by county x year) for fan charts
hist_json <- lapply(nodes, \(nd) { s <- R_cy[node == nd]
  list(c = rn(sapply(years, \(y) s$cases[match(paste(counties$ck, y), paste(s$ck, s$Year))])),
       d = rn(sapply(years, \(y) s$deaths[match(paste(counties$ck, y), paste(s$ck, s$Year))]))) }) |> setNames(nodes)
say("   step7: fc_json <- lapply")
fc_json <- lapply(names(FC), \(nd) { f <- FC[[nd]]
  sc <- \(a, i) rn(aperm(a[, , i, drop = FALSE], c(1, 2, 3)))
  out <- list()
  for (si in 1:2) out[[c("frozen", "trend")[si]]] <- list(
    c = rn(f$cases$est[, , si]), cl = rn(f$cases$lo[, , si]), ch = rn(f$cases$hi[, , si]),
    d = rn(f$deaths$est[, , si]), a = rn(f$dalys$est[, , si]), al = rn(f$dalys$lo[, , si]), ah = rn(f$dalys$hi[, , si]),
    nc = rn(f$cases$n_est[, si]), ncl = rn(f$cases$n_lo[, si]), nch = rn(f$cases$n_hi[, si]),
    nd = rn(f$deaths$n_est[, si]), na = rn(f$dalys$n_est[, si]), nal = rn(f$dalys$n_lo[, si]), nah = rn(f$dalys$n_hi[, si]))
  out }) |> setNames(names(FC))
say("   step7: # condition-level table")
# condition-level tables: EVERY condition x 8 methods x all metrics, national and county, + linked sources
cnum <- function(x) round(ifelse(is.finite(x), x, NA_real_), 1)
sum_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
cond_tab <- E[, lapply(.SD, sum_na), by = .(cond, method), .SDcols = COUNT_M]
pop_nat <- sum(avgpop)
cond_tab[, `:=`(prev_per_100k = cases / pop_nat * 1e5, mort_per_100k = deaths / pop_nat * 1e5, daly_rate_per_100k = dalys / pop_nat * 1e5)]
cond_lab <- function(tb) tb[, `:=`(condition = unname(REF$names[cond]),
  gbd_cause = gbd$cause_name[match(cond_unit$unit[match(cond, cond_unit$cond)], gbd$cause_key)])]
cond_lab(cond_tab)
fwrite(cond_tab, "Outputs/bod_condition_national_all_metrics.csv")
cty_cond <- cond_lab(E[, c("cond", "ck", "method", COUNT_M), with = FALSE])
cty_cond[, pop := avgpop[match(ck, counties$ck)]][, `:=`(prev_per_100k = cases / pop * 1e5, mort_per_100k = deaths / pop * 1e5, daly_rate_per_100k = dalys / pop * 1e5)]
arrow::write_parquet(as.data.frame(cty_cond), "Outputs/bod_condition_county_all_metrics.parquet")

dw_by <- setNames(REF$dw[conds_all], conds_all)
src <- if (is.null(tri)) NULL else tri[!duplicated(tri$icd_code), ]
src_tags <- bod_source_tags(TF$log, aligned, programme, anchors, floors, as.data.table(cond_node))
fwrite(src_tags, "Outputs/bod_triangulated_sources.csv")
nat_m <- split(cond_tab, by = "cond")
big <- cond_tab[method == "Consensus" & cases >= 10, cond]
cty_m <- split(E[cond %in% big], by = "cond")
cond_json <- lapply(names(nat_m), \(cd) {
  x <- nat_m[[cd]]; x <- x[match(ALL_M, method)]
  mat <- lapply(COUNT_M, \(m) cnum(x[[m]]))
  k <- match("Consensus", ALL_M); j <- if (is.null(src)) NA else match(cd, src$icd_code)
  o <- list(code = toupper(cd), name = unname(REF$names[cd]), unit = cond_unit$unit[match(cd, cond_unit$cond)],
            c = mat[[1]], d = mat[[2]][k], a = mat[[5]][k], m = mat,
            dw = unname(dw_by[cd]), bay = cd %in% CT$est$cond[CT$est$method == "Bayesian"],
            claims = if (is.na(j)) NA else cnum(src$claims_patients_annual[j]),
            util = if (is.na(j)) NA else cnum(src$util_patients_lower[j]))
  t_ <- match(cd, src_tags$cond); if (!is.na(t_)) { o$sc <- src_tags$sc[t_]; o$sd <- src_tags$sd[t_] }
  if (cd %in% big) { w <- cty_m[[cd]]       # [method][metric][county]
    o$km <- lapply(ALL_M, \(md) { v <- w[method == md]; v <- v[match(counties$ck, ck)]; lapply(COUNT_M, \(m) if (all(is.na(v[[m]]))) NULL else round(v[[m]], 1)) }) }
  o })
say("   conditions in dashboard:", length(cond_json))
say("   step7: patient flow and landing-page figures")
source("R/11_flow_figures.R")
story <- bod_story(years, counties, cyc_cond, CYC, vapply(cond_json, `[[`, "", "code"))
source("R/12_profile_data.R")
profile <- bod_profile(years, counties)      # Overview animation
source("R/13_detail_table.R")                # county x year x age x sex x condition, all metrics (local only)
gbd_by_cond <- unique(fread("Outputs/bod_condition_national_all_metrics.csv", select = c("cond", "gbd_cause")))
invisible(bod_detail(years, gbd_lookup = setNames(gbd_by_cond$gbd_cause, gbd_by_cond$cond),
                     tri = if (is.null(claims_cells)) NULL else list(est = TF$est, consensus = cons_before, cells = claims_cells), aligned = aligned))
invisible(bod_detail_bayes(years, gbd_lookup = setNames(gbd_by_cond$gbd_cause, gbd_by_cond$cond), aligned = aligned))
source("R/17_analyzed_export.R"); invisible(bod_export_analyzed())   # analyzed.parquet in the project folder (confidential)
source("R/18_forecast_2035.R"); invisible(bod_forecast_2035(years, horizon_end = max(years) + CFG$forecast_h))   # Triangulated and Consensus rates on KNBS population, same horizon
source("R/25_codem_deaths.R")                 # CODEm-style ensemble for deaths by cause (Death model tab); needs the trend file written just above
codem <- tryCatch(bod_codem_payload(bod_codem_deaths(ck_order = counties$ck, cfg = modifyList(CODEM_CFG, list(workers = CFG$workers))), meta_nodes, counties$ck),
                  error = function(e) { say("   death model skipped:", conditionMessage(e)); NULL })
source("R/22_forecast_intervals.R"); invisible(bod_forecast_intervals())   # 95% credible intervals for the forecast
source("R/19_burden_workbook.R"); invisible(bod_burden_workbook(years))   # yearly burden of disease in one workbook (confidential)
say("   step7: # triangulation per node")
# triangulation per node
tri_json <- if (is.null(tri_node)) list() else
  split(tri_node, tri_node$node) |> lapply(\(d) list(claims = rn(d$claims_patients), util = rn(d$util_patients)))
say("   step7: # geometry (equirect")
# geometry (equirectangular, simplified)
suppressMessages(sf::sf_use_s2(FALSE))
shp <- sf::st_read(BOD_SHP, quiet = TRUE) |> mutate(ck = .ckey(NAME_1))
shp <- sf::st_simplify(shp, dTolerance = 0.012, preserveTopology = TRUE)[match(counties$ck, .ckey(sf::st_read(BOD_SHP, quiet = TRUE)$NAME_1)), ]
bb <- sf::st_bbox(shp); kx <- cos(mean(c(bb["ymin"], bb["ymax"])) * pi / 180)
W <- 760; sc_ <- W / ((bb["xmax"] - bb["xmin"]) * kx); Hh <- as.numeric((bb["ymax"] - bb["ymin"]) * sc_)
prj <- function(m) sprintf("%.1f %.1f", (m[, 1] - bb["xmin"]) * kx * sc_, (bb["ymax"] - m[, 2]) * sc_)
geom_d <- vapply(sf::st_geometry(shp), \(g) {
  rings <- if (inherits(g, "MULTIPOLYGON")) unlist(unclass(g), recursive = FALSE) else unclass(g)
  paste0(vapply(rings, \(ring) paste0("M", paste(prj(ring), collapse = "L"), "Z"), ""), collapse = "")
}, "")
cent <- sf::st_coordinates(suppressWarnings(sf::st_centroid(sf::st_geometry(shp))))
cent_xy <- cbind((cent[, 1] - bb["xmin"]) * kx * sc_, (bb["ymax"] - cent[, 2]) * sc_)
counties_json <- tibble(ck = counties$ck, name = counties$county, pop = round(avgpop), d = geom_d,
                        cx = round(cent_xy[, 1], 1), cy = round(cent_xy[, 2], 1)) |>
  left_join(COV, by = "ck") |> mutate(across(where(is.numeric), \(x) round(x, 3)))
hist_pop <- POP; pop_json <- lapply(seq_len(NCO), \(i) round(POP[i, ])); names(pop_json) <- counties$ck
source("R/15_ihme.R")                       # IHME GBD estimates, for comparison only
ihme <- tryCatch(bod_ihme(years, gbd, counties), error = function(e) { say("   IHME comparison skipped:", conditionMessage(e)); NULL })
# official registered and expected deaths beside the yearly estimates
official <- tryCatch({
  off <- data.table::fread("config/knbs_deaths_national.csv")[year %in% years]
  est <- data.table::as.data.table(dplyr::collect(dplyr::summarise(dplyr::group_by(arrow::open_dataset("Outputs/bod_detail_county_year_age_sex.parquet"), year, method), d = sum(deaths, na.rm = TRUE))))
  yr <- function(m) round(est[method == m]$d[match(off$year, est[method == m]$year)])
  list(year = off$year, registered = off$registered, expected = off$expected, tri = yr("Triangulated"), cons = yr("Consensus"))
}, error = function(e) { say("   official deaths table skipped:", conditionMessage(e)); NULL })
say("   step7: payload <- list(")
payload <- list(
  meta = list(fit_years = fit_years, updated = format(Sys.time(), "%Y-%m-%d %H:%M"), window = REF$window, years = years, fyears = fyears,
              n_records = REF$n_records, last_record = format(REF$last_record, "%Y-%m-%d"),
              n_conditions = length(conds_all), n_causes = sum(meta_nodes$level > 0 & meta_nodes$id %in% unit_nodes | !meta_nodes$leaf & meta_nodes$level > 0),
              n_gbd_listed = nrow(gbd) - 1, methods = ALL_M, bayes = CFG$bayes, unmapped_share = round(unmapped_share, 4),
              geoW = W, geoH = round(Hh), tz = Sys.timezone(), scenario_note = list(
                frozen = "Covariates held at mini-KDHS 2025-26 values.",
                trend = sprintf("2022 to 2025-26 county change continues, damped x%.1f per year, bounded 0-100%%.", CFG$trend_damping))),
  counties = counties_json, nodes = meta_nodes, est = est_json, hist = hist_json, fc = fc_json,
  ihme = ihme, codem = codem, coef = FC_COEF, cond = cond_json, tri = tri_json, ext = ext, knbs = knbs, official = official, story = story, profile = profile, pop = pop_json, avgpop = as.list(setNames(round(avgpop), counties$ck)))

# =============================================================================
# 8. WRITE OUTPUTS: dashboard + tidy tables ------------------------------------
# =============================================================================
say("8/8 writing dashboard and tables")
dir.create(file.path(CFG$out_dir, "lib"), recursive = TRUE, showWarnings = FALSE)
plotly_js <- system.file("htmlwidgets/lib/plotlyjs/plotly-latest.min.js", package = "plotly")
if (!nzchar(plotly_js) || !file.exists(plotly_js)) plotly_js <- list.files(system.file("htmlwidgets/lib", package = "plotly"), "plotly.*min.js$", recursive = TRUE, full.names = TRUE)[1]
file.copy(plotly_js, file.path(CFG$out_dir, "lib", "plotly.min.js"), overwrite = TRUE)
tpl <- readLines("dashboard/bod_dashboard_template.html", warn = FALSE) |> paste(collapse = "\n")
json <- toJSON(payload, auto_unbox = TRUE, na = "null", digits = NA, null = "null")
json <- iconv(json, "UTF-8", "UTF-8", sub = ""); tpl <- iconv(tpl, "UTF-8", "UTF-8", sub = "")   # drop stray non-UTF-8 bytes in ICD names
html <- sub("/*__DATA__*/null", json, tpl, fixed = TRUE)
writeLines(html, file.path(CFG$out_dir, "index.html"), useBytes = TRUE)
source("R/27_year_view.R", local = new.env())     # single-year files for the Year selector
source("R/28_split_dashboard.R", local = TRUE); bod_split_dashboard(file.path(CFG$out_dir, "index.html"))   # faster first load
source("R/29_diagnostics.R", local = TRUE); bod_diagnostics(CFG$out_dir)   # model diagnostics and sensitivity tab
# tidy exports
long_tab <- R_est[, .(cause = gbd$cause_name[match(node, gbd$cause_key)], node, ck, method, cases, deaths, yll, yld, dalys)]
long_tab[, county := cnty_name[ck]][, `:=`(prev_per_100k = cases / avgpop[match(ck, counties$ck)] * 1e5,
                                          daly_rate_per_100k = dalys / avgpop[match(ck, counties$ck)] * 1e5)]
long_tab[node == "ALL", cause := "All conditions"]
arrow::write_parquet(as.data.frame(long_tab), "Outputs/bod_gbd_cause_county_all_methods.parquet")
fwrite(long_tab[method == "Consensus"], "Outputs/bod_gbd_cause_county_consensus.csv")
fc_tab <- rbindlist(lapply(names(FC), \(nd) rbindlist(lapply(c("frozen", "trend"), \(sn) { si <- match(sn, c("frozen", "trend")); f <- FC[[nd]]
  data.table(node = nd, cause = if (nd == "ALL") "All conditions" else gbd$cause_name[match(nd, gbd$cause_key)], scenario = sn,
             ck = rep(counties$ck, H), county = rep(cnty_name[counties$ck], H), year = rep(fyears, each = NCO),
             cases = as.vector(f$cases$est[, , si]), cases_lo = as.vector(f$cases$lo[, , si]), cases_hi = as.vector(f$cases$hi[, , si]),
             deaths = as.vector(f$deaths$est[, , si]), dalys = as.vector(f$dalys$est[, , si]),
             dalys_lo = as.vector(f$dalys$lo[, , si]), dalys_hi = as.vector(f$dalys$hi[, , si])) }))))
fwrite(fc_tab, "Outputs/bod_forecast_county_cause.csv")
say("DONE in", round(difftime(Sys.time(), t_start, units = "mins"), 1), "min | open", file.path(CFG$out_dir, "index.html"))
if (interactive()) utils::browseURL(file.path(CFG$out_dir, "index.html"))
