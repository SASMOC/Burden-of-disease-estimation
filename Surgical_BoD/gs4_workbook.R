# =============================================================================
# Burden-of-disease workbook for the 51 surgical conditions (interventions) of
# 'All Surgical Procedures' (Google Sheet 1GeHryEuM4T0uXDKMe65xHlccG9cepOJ6),
# in the layout of the Ommaya BoD workbook, plus the overall / in need / target
# populations to paste into the sheet.
# =============================================================================
#   Populations (51)       one row per condition: overall, in need, target (best / low / high),
#                          target adjusted for SHA registration, with the sheet's wording
#   Populations by ICD-11  the same per ICD-11 code: Unadjusted, M1, M2, M3, M1b, M5, M7 Bayesian,
#                          KHIS aggregate, triangulated, proportion needing surgery, target
#   BoD (County)           condition x county x year x sex x age band: population, cases under every
#                          method (+ KHIS aggregate, triangulated), target, deaths, DALYs
#   National Summary       condition x year x sex x age band (counties summed)
#   Annual Totals          condition x year
#   Summary by Method      condition x method: cases, deaths, DALYs, YLL, YLD, rates, CFR, ASR, PAF (95% intervals)
#   Metadata               conditions, ICD-11 codes, disability weights, methods, formulas
#
# Definitions
#   In need   cases/yr of the listed ICD-11 codes. Per code, the higher of M1b Level 4-6, M7 Bayesian and the
#             KHIS aggregate (project rule, CFG$tri_sources); nested codes (e.g. NC72 and NC72.2) are made
#             mutually exclusive first, so no record is counted twice; summed over the codes.
#   Overall   people with the broader condition group: every tracker record in the same ICD-11 Level 5 group
#             (Level 4 when Level 5 is blank) as any listed code, M1b-weighted, annual mean 2022-2025, or the
#             KHIS aggregate estimate of that group when it is higher.
#   Target    in need x proportion needing surgery (pl / pb / ph) x share receiving this procedure
#             (sl / sb / sh); proportions from proportion_needing_surgery_by_icd11.csv.
#   KHIS aggregate   county-year KHIS total x the code's share of the tracker records in its family
#             (arthritis & joint pain: Arthropathies Level 3; new cancer patients: neoplasms), sex and age
#             from the tracker. Only these two KHIS extracts exist locally; other conditions have no KHIS value.
#
# Run from the project root after run_gs4.R:  source("Surgical_BoD/gs4_workbook.R")
# =============================================================================
source("R/00_setup.R"); source("R/01_helpers.R"); source("R/04_load_reference.R")
suppressMessages({ library(dplyr); library(tidyr); library(stringr); library(readxl); library(data.table); library(openxlsx); library(purrr); library(arrow) })
select <- dplyr::select; filter <- dplyr::filter; rename <- dplyr::rename   # MASS (00_setup.R) masks select

RUN_DIR  <- Sys.getenv("GS4_RUN", file.path("Outputs", paste0("Surgical_GS4_BoD_", format(Sys.Date(), "%Y%m%d"))))
PROP_CSV <- "Outputs/Specialized_Surgeries_Filled_20261015/proportion_needing_surgery_by_icd11.csv"
OUT_FILE <- file.path(RUN_DIR, paste0("Surgical_Conditions_BoD_51_", format(Sys.Date(), "%Y%m%d"), ".xlsx"))
YEARS <- 2022:2025
SHA_REG <- 0.58            # share registered with SHA: 'Adjusting for the SHA registration' / 'Target population number' in the sheet
ckey <- function(x) str_to_lower(str_replace_all(x, "[^A-Za-z]", ""))
sdiv <- function(n, d) ifelse(is.na(d) | d == 0, 0, n / d)
fix_trk_age <- function(x) case_when(x %in% c("1-2", "3-4") ~ "1-4", x == "<1" ~ "0 - 1",
                                     x %in% c("80-84", "85-89", "90-94", "95+") ~ "80+", TRUE ~ x)
age_band <- function(a) case_when(
  a %in% c("0 - 1", "1-4") ~ "00-04", a %in% c("5-9", "10-14") ~ "05-14", a %in% c("15-19", "20-24", "25-29") ~ "15-29",
  a %in% c("30-34", "35-39", "40-44") ~ "30-44", a %in% c("45-49", "50-54", "55-59") ~ "45-59", !is.na(a) ~ "60+")
fmt <- function(x, d = 0) ifelse(is.na(x), "", formatC(x, format = "f", digits = d, big.mark = ","))
fmt3 <- function(v, lo, hi, d = 0, suffix = "") ifelse(is.na(v), "", paste0(fmt(v, d), suffix, ifelse(is.na(lo) | is.na(hi), "", paste0("  (", fmt(lo, d), suffix, " – ", fmt(hi, d), suffix, ")"))))

# ---- pipeline results ----------------------------------------------------------
R <- readRDS(file.path(RUN_DIR, "gs4_bod_long.rds"))
iv   <- R$map |> filter(is_intervention) |> transmute(no, intervention, specialty, complexity, condition, icd_listed = icd)
cond <- R$groups |> filter(group_type == "Condition") |> transmute(gid, no = parent_no, code = icd_code, label) |>
  distinct(no, code, .keep_all = TRUE)       # a code entered twice for one intervention is analysed once
ivg  <- R$groups |> filter(group_type == "Intervention") |> transmute(gid, no)
LL   <- R$long |> select(-any_of(c("no", "label")))
cat("interventions:", nrow(iv), "| codes:", nrow(cond), "\n")

METH <- c(Unadjusted = "Unadjusted", M1 = "M1 Facility", M2 = "M2 Catchment", M3 = "M3 Bed capacity",
          M1b = "M1b Level 4-6", M5 = "M5 MOH 718", M7 = "M7 Bayesian (median, 95% CrI)")
SRC <- c(Unadjusted = "Unadjusted", M1 = "M1_Facility", M2 = "M2_Catchment", M3 = "M3_BedCapacity",
         M1b = "M1b_Level4_6", M5 = "M5_MOH718", M7 = "Bayesian")
cellkey <- c("county", "Year", "gender", "age_band")

# ---- tracker records (KHIS shares, sex/age, overall population) -----------------
ref <- load_reference_data(pop_path = "Surgical_BoD/cache/population_warehouse.csv")
cty <- ref$population |> mutate(county = fix_county_names(county), ck = ckey(county)) |> distinct(ck, county)
fac <- ref$facilities_df |> mutate(code = as.character(code)) |> select(code, fac_county = county)
dfs <- readRDS("Cache/dfs_df_clean.rds")
trk <- dfs |>
  transmute(Final_Code = str_to_lower(Final_Code), Level2, Level3, Level4, Level5, Year,
            `Organisation unit code` = as.character(`Organisation unit code`),
            mode = if_else(`M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown"), "Mortality", "Morbidity"),
            gender = str_to_lower(gender), age_group = fix_trk_age(`Age years categorical`)) |>
  filter(!is.na(Final_Code))
rm(dfs); gc()
w <- fread("Data for analysis HBTAP/Burden of Disease Analysis - facilityweights.csv") |> as_tibble() |>
  group_by(county) |> summarise(w = first(na.omit(`weights by_level_4_6`))) |>
  mutate(ck = ckey(fix_county_names(county)), mult = sdiv(1, w)) |> select(ck, mult)
trk <- trk |> left_join(fac, by = c("Organisation unit code" = "code")) |>
  mutate(ck = ckey(fix_county_names(fac_county))) |> left_join(w, by = "ck") |>
  mutate(grp5 = coalesce(Level5, Level4), is_arth = str_detect(Level3, regex("arthropath", TRUE)) %in% TRUE,
         is_arth_khis = (str_detect(Level3, regex("arthropath", TRUE)) & Level4 %in% c("Osteoarthritis", "Inflammatory arthropathies")) %in% TRUE,
         is_neo = (Level2 == "Neoplasms" & !str_detect(Level3, regex("anaemia|coagulation|spleen|haemorrhagic|erythrocyte|white blood|blood", TRUE))) %in% TRUE,
         age_band = age_band(age_group))
setDT(trk)

# ---- KHIS aggregates (county x year) ----------------------------------------------
read_khis <- function(file, col) {
  x <- suppressMessages(read_excel(file)); names(x)[c(1, 3)] <- c("Year", "unit")
  x |> transmute(Year = as.integer(Year), ck = ckey(str_remove(unit, " County$")), khis = replace_na(suppressWarnings(as.numeric(.data[[col]])), 0)) |>
    left_join(cty, by = "ck") |> select(county, Year, khis)
}
FAM <- list(
  arthritis = list(khis = read_khis("Surgical_BoD/Arthrities_jointpain.xls", "Arthritis, Joint pains etc."),
                   base = trk[is_arth == TRUE], label = "KHIS arthritis & joint pains"),
  neoplasm  = list(khis = read_khis("Cancer_types reported_KHIS_aggregate.xls", "Total number of new cancer patients"),
                   base = trk[is_neo == TRUE & Year %in% YEARS & mode == "Morbidity"], label = "KHIS new cancer patients"))
for (f in names(FAM)) FAM[[f]]$denom <- nrow(FAM[[f]]$base)
fcount <- trk[, .(n = .N, n_arth = sum(is_arth_khis), n_neo = sum(is_neo & Year %in% YEARS & mode == "Morbidity")), by = Final_Code]
code_family <- function(code) {          # family when most tracker records with this prefix lie inside it
  s <- fcount[startsWith(Final_Code, str_to_lower(code))]
  if (!nrow(s) || sum(s$n) == 0) return(NA_character_)
  if (sum(s$n_arth) / sum(s$n) >= 0.5) "arthritis" else if (sum(s$n_neo) / sum(s$n) >= 0.5) "neoplasm" else NA_character_
}
code_share <- function(code, fam) sum(startsWith(FAM[[fam]]$base$Final_Code, str_to_lower(code))) / FAM[[fam]]$denom
code_dist <- function(code, fam) {        # P(sex, age band | code), tracker morbidity 2022-2025; family distribution if the code is rare
  pick <- function(d) d[mode == "Morbidity" & Year %in% YEARS & gender %in% c("female", "male") & !is.na(age_group), .N, by = .(gender, age_band)]
  d <- pick(trk[startsWith(Final_Code, str_to_lower(code)) & (if (fam == "arthritis") is_arth_khis else is_neo)])
  if (sum(d$N) < 20) d <- pick(FAM[[fam]]$base)
  d[, p := N / sum(N)][, .(gender, age_band, p)]
}
khis_cells <- function(code, fam) {       # county x year x sex x age band cases for one code (inclusive of nested codes)
  k <- as.data.table(FAM[[fam]]$khis)[Year %in% YEARS]
  k[, cases := khis * code_share(code, fam)]
  d <- code_dist(code, fam)
  k[, .(county, Year, cases)][, as.list(d), by = .(county, Year, cases)][, .(county, Year, gender, age_band, cases = cases * p)]
}

# ---- 1. code-level cells (pipeline) --------------------------------------------------
xdir <- list.files(RUN_DIR, "^Cross_tab_age_sex_county_year", full.names = TRUE)[1]
xt <- as.data.table(open_dataset(xdir) |> collect()); setkey(xt, NULL)   # arrow leaves a key on unsorted data; drop it
cat("cross-tab rows:", nrow(xt), "\n")
case_cols  <- paste0("Morbidity cases - ", METH)
death_cols <- paste0("Mortality deaths - ", METH)
daly_cols  <- paste0("DALYs - ", METH)
tri_lab    <- "Triangulated (higher of M1b, M7)"
xc <- xt[gid %in% cond$gid, c("gid", cellkey, case_cols, paste0("Mortality deaths - ", c(METH, tri_lab)), paste0("Morbidity cases - ", tri_lab)), with = FALSE]
setnames(xc, case_cols, names(METH)); setnames(xc, paste0("Mortality deaths - ", METH), paste0("d_", names(METH)))
setnames(xc, paste0("Morbidity cases - ", tri_lab), "tri_pipeline")
xc <- merge(xc, as.data.table(cond), by = "gid")
for (j in c(names(METH), paste0("d_", names(METH)), "tri_pipeline")) set(xc, which(is.na(xc[[j]])), j, 0)

# make nested codes mutually exclusive within an intervention (child codes are subtracted from the parent)
nested <- cond |> inner_join(cond, by = "no", suffix = c("", "_c"), relationship = "many-to-many") |>
  filter(code != code_c, startsWith(str_to_lower(code_c), str_to_lower(code))) |> select(no, parent = code, child = code_c)
cat("nested code pairs made exclusive:", nrow(nested), "\n")
cat("duplicate (no, code, cell) rows in code cells:", sum(duplicated(xc[, c("no", "code", cellkey), with = FALSE])), "| duplicate (no, code) in cond:", sum(duplicated(cond[c("no", "code")])), "\n")
excl_cells <- function(X, valcols) {
  X <- copy(X)
  if (!nrow(nested)) return(X)
  for (i in seq_len(nrow(nested))) {
    nn <- nested[i, ]
    ch <- X[no == nn$no & code == nn$child, c(cellkey, valcols), with = FALSE]
    if (!nrow(ch)) next
    setnames(ch, valcols, paste0("ch_", valcols))
    ip <- which(X$no == nn$no & X$code == nn$parent)
    m <- merge(X[ip, cellkey, with = FALSE][, .i := ip], ch, by = cellkey, all.x = TRUE)
    for (v in valcols) set(X, m$.i, v, pmax(X[[v]][m$.i] - replace_na(m[[paste0("ch_", v)]], 0), 0))
  }
  X
}
xe <- excl_cells(xc, c(names(METH), paste0("d_", names(METH)), "tri_pipeline"))

# KHIS cells per code (exclusive of nested codes, same rule)
cond$family <- map_chr(cond$code, code_family)
kc <- rbindlist(lapply(which(!is.na(cond$family)), function(i) {
  khis_cells(cond$code[i], cond$family[i])[, `:=`(no = cond$no[i], code = cond$code[i], gid = cond$gid[i])]
}), fill = TRUE)
if (nrow(kc)) {
  setnames(kc, "cases", "KHIS")
  cat("duplicate KHIS cells:", sum(duplicated(kc[, c("no", "code", cellkey), with = FALSE])), "\n")
  kc <- kc[, .(KHIS = sum(KHIS), gid = gid[1]), by = c("no", "code", cellkey)]
  kc <- merge(kc, xe[, .(gid, no, code)][, .SD[1], by = gid][, .(gid)], by = "gid", all.x = FALSE)
  kc <- excl_cells(kc[, `:=`(no = no)], "KHIS")
}
cat("KHIS-family codes:", sum(!is.na(cond$family)), "of", nrow(cond), "\n")

# ---- 2. national code-level table and triangulation ------------------------------------
tot <- function(DT, v) DT[, .(v = sum(get(v), na.rm = TRUE) / length(YEARS)), by = .(no, code)]
cn <- cond |> select(no, code, label, family)
for (m in names(METH)) cn <- cn |> left_join(as_tibble(tot(xe, m)) |> rename(!!m := v), by = c("no", "code"))
cn <- cn |> left_join(as_tibble(tot(xe, "tri_pipeline")) |> rename(tri_pipeline = v), by = c("no", "code"))
cn <- cn |> left_join(if (nrow(kc)) as_tibble(tot(kc, "KHIS")) |> rename(KHIS_aggregate = v) else tibble(no = integer(), code = character(), KHIS_aggregate = numeric()), by = c("no", "code"))
tri_cols <- c("M1b", "M7", "KHIS_aggregate")
cn$Triangulated <- apply(cn[tri_cols], 1, function(v) if (all(is.na(v))) NA_real_ else max(v, na.rm = TRUE))
cn$tri_source <- apply(cn[tri_cols], 1, function(v) if (all(is.na(v))) "no tracker records" else c("M1b Level 4-6", "M7 Bayesian", "KHIS aggregate")[which.max(replace(v, is.na(v), -Inf))])
cn <- cn |> mutate(Triangulated = coalesce(Triangulated, 0))

# ---- 3. proportions needing surgery -----------------------------------------------------
nk <- function(x) str_sub(str_to_lower(str_replace_all(x, "[^A-Za-z]", "")), 1, 22)   # intervention name key
alias <- c("LA88.4" = "LA88.0", "BD50.3" = "BD51.0")
prop <- read.csv(PROP_CSV) |> as_tibble() |> mutate(ik = nk(intervention)) |>
  select(ik, icd_sheet, pl, pb, ph, sl, sb, sh, grade, basis) |> distinct(ik, icd_sheet, .keep_all = TRUE)
pcode <- prop |> group_by(icd_sheet) |> slice(1) |> ungroup() |> select(-ik) |> rename(prop_code2 = icd_sheet)
cn <- cn |> left_join(iv |> select(no, intervention), by = "no") |>
  mutate(ik = nk(intervention), pcode = coalesce(unname(alias[code]), code)) |>
  left_join(prop, by = c("ik", "pcode" = "icd_sheet"))
miss <- is.na(cn$pb)                                       # same code in another intervention of the proportions file
fb <- cn[miss, c("no", "code", "pcode")] |> left_join(pcode, by = c("pcode" = "prop_code2"))
for (v in c("pl", "pb", "ph", "sl", "sb", "sh", "grade", "basis")) cn[[v]][miss] <- fb[[v]]
cn$prop_basis <- ifelse(!miss, "proportions file (intervention + code)", NA_character_)
cn$prop_basis[miss] <- ifelse(!is.na(fb$pb), "proportions file (same code, other intervention)", NA_character_)
gen <- is.na(cn$pb)                                        # generic placeholder, to be confirmed by the specialty
cn$pl[gen] <- 0.2; cn$pb[gen] <- 0.3; cn$ph[gen] <- 0.5; cn$sl[gen] <- cn$sb[gen] <- cn$sh[gen] <- 1
cn$grade[gen] <- "E - generic placeholder (to be confirmed by the specialty)"
cn$basis[gen] <- "No condition-specific estimate: generic 30% (20%-50%)"; cn$prop_basis[gen] <- "generic placeholder"
cat("proportions: file", sum(!miss), "| other intervention", sum(miss & !gen), "| generic placeholder", sum(gen), "\n")
cn <- cn |> mutate(target_low = Triangulated * pl * sl, target = Triangulated * pb * sb, target_high = Triangulated * ph * sh)

# cell-level triangulation, source chosen per code at national level
srcmap <- cn |> select(no, code, tri_source)
cells <- merge(xe, as.data.table(srcmap), by = c("no", "code"), all.x = TRUE)
if (nrow(kc)) cells <- merge(cells, kc[, .(no, code, county, Year, gender, age_band, KHIS)], by = c("no", "code", cellkey), all = TRUE)
cells[, KHIS := replace_na(KHIS, 0)]
for (j in c(names(METH), paste0("d_", names(METH)), "tri_pipeline")) set(cells, which(is.na(cells[[j]])), j, 0)
cells[is.na(tri_source), tri_source := srcmap[match(paste(no, code), paste(srcmap$no, srcmap$code)), ]$tri_source]
cells[, tri_cell := fcase(tri_source == "KHIS aggregate", KHIS, tri_source == "M7 Bayesian", M7, default = M1b)]
cells <- merge(cells, as.data.table(cn[c("no", "code", "pl", "pb", "ph", "sl", "sb", "sh")]), by = c("no", "code"), all.x = TRUE)
cells[, `:=`(t_low = tri_cell * pl * sl, t_best = tri_cell * pb * sb, t_high = tri_cell * ph * sh)]
cellsum <- cells[, .(KHIS_aggregate = sum(KHIS), tri_khis = sum(tri_cell), target_low = sum(t_low), target = sum(t_best), target_high = sum(t_high)), by = c("no", cellkey)]

# ---- 4. overall population per intervention -------------------------------------------------
mor <- trk[mode == "Morbidity" & Year %in% YEARS]
gtot <- function(recs) sum(recs$mult, na.rm = TRUE) / length(YEARS)
overall <- map_dfr(iv$no, function(n) {
  cds <- str_to_lower(cond$code[cond$no == n])
  hit <- trk[Reduce(`|`, lapply(cds, function(cd) startsWith(Final_Code, cd))), .(Level3, grp5)] |> distinct()
  per <- map_dfr(seq_len(nrow(hit)), function(i) {          # each ICD-11 group separately: tracker M1b, or the KHIS family estimate when higher
    h <- hit[i]; recs <- mor[h, on = .(Level3, grp5), nomatch = 0]
    m1b <- gtot(recs); kh <- NA_real_; kdef <- NA_character_
    for (f in names(FAM)) {
      inside <- (if (f == "arthritis") trk[h, on = .(Level3, grp5), nomatch = 0]$is_arth_khis else trk[h, on = .(Level3, grp5), nomatch = 0]$is_neo)
      if (length(inside) && mean(inside) >= 0.5) {
        nrec <- nrow(FAM[[f]]$base[h, on = .(Level3, grp5), nomatch = 0][if (f == "arthritis") is_arth_khis else is_neo])
        kh <- sum(FAM[[f]]$khis$khis[FAM[[f]]$khis$Year %in% YEARS]) / length(YEARS) * nrec / FAM[[f]]$denom
        kdef <- paste0(FAM[[f]]$label, " x ", sprintf("%.2f%%", 100 * nrec / FAM[[f]]$denom))
      }
    }
    tibble(group = coalesce(h$grp5, "unspecified"), m1b = m1b, kh = kh, use = max(m1b, kh, na.rm = TRUE),
           src = if (!is.na(kh) && kh > m1b) kdef else "tracker M1b")
  })
  tibble(no = n, overall_groups = paste(sort(unique(per$group)), collapse = "; "), overall_m1b = sum(per$m1b),
         overall_khis = if (all(is.na(per$kh))) NA_real_ else sum(per$kh, na.rm = TRUE), overall_cases = sum(per$use),
         overall_source = if (any(per$src != "tracker M1b")) paste(unique(per$src[per$src != "tracker M1b"]), collapse = " + ") else "tracker, M1b-weighted")
})

# ---- 5. summary per intervention ------------------------------------------------------------
msum <- function(v) if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE)
conds_txt <- cn |> left_join(R$map |> filter(is_intervention) |> select(no, condition_human = condition), by = "no") |>
  group_by(no) |> summarise(codes = paste(code, collapse = "; "), .groups = "drop")
summ <- cn |> group_by(no) |>
  summarise(across(c(all_of(names(METH)), KHIS_aggregate, Triangulated), msum), target_low = sum(target_low), target = sum(target),
            target_high = sum(target_high), tri_sources = paste(unique(tri_source), collapse = " / "), .groups = "drop") |>
  left_join(iv, by = "no") |> left_join(conds_txt, by = "no") |> left_join(overall, by = "no") |>
  mutate(overall_cases = pmax(overall_cases, Triangulated), in_need_pct_of_overall = 100 * Triangulated / overall_cases,
         target_pct_of_in_need = 100 * target / Triangulated, target_sha = target * SHA_REG,
         target_low_sha = target_low * SHA_REG, target_high_sha = target_high * SHA_REG)

# ---- 6. BoD tabs (intervention level, from the pipeline cross-tab) -----------------------------
xi <- xt[gid %in% ivg$gid]; xi <- merge(xi, as.data.table(ivg), by = "gid")
pop_cell <- xi[, .(population = max(population, na.rm = TRUE)), by = c("no", cellkey)]
xi <- xi[, c("no", cellkey, case_cols, paste0("Morbidity cases - ", tri_lab), death_cols, paste0("Mortality deaths - ", tri_lab),
             daly_cols, paste0("DALYs - ", tri_lab)), with = FALSE]
xi <- merge(xi, cellsum, by = c("no", cellkey), all = TRUE)
xi <- merge(xi, pop_cell, by = c("no", cellkey), all.x = TRUE)
xi <- merge(xi, as.data.table(iv[c("no", "intervention", "specialty", "complexity")]), by = "no", all.x = TRUE)
xi <- merge(xi, as.data.table(conds_txt), by = "no", all.x = TRUE)
num <- names(xi)[sapply(xi, is.numeric)]; num <- setdiff(num, c("no", "Year"))
for (j in num) set(xi, which(is.na(xi[[j]])), j, 0)
# KHIS aggregate counts only the codes in its family; triangulated incl. KHIS replaces the code-level pipeline part
xi[, tri_incl_khis := pmax(`Morbidity cases - Triangulated (higher of M1b, M7)` - 0, 0) ]
tri_by <- cells[, .(tri_pipe_codes = sum(tri_pipeline)), by = c("no", cellkey)]
xi <- merge(xi, tri_by, by = c("no", cellkey), all.x = TRUE); xi[is.na(tri_pipe_codes), tri_pipe_codes := 0]
xi[, tri_incl_khis := `Morbidity cases - Triangulated (higher of M1b, M7)` - tri_pipe_codes + tri_khis]    # intervention-level pipeline tri, with code-level KHIS winners swapped in
xi[tri_incl_khis < 0, tri_incl_khis := 0]
dw_eff <- LL |> filter(level == "national", source == "M1b_Level4_6", measure %in% c("cases", "yld")) |>
  inner_join(ivg, by = "gid") |> select(no, measure, value) |> pivot_wider(names_from = measure, values_from = value) |>
  transmute(no, dw_eff = sdiv(yld, cases))
xi <- merge(xi, as.data.table(dw_eff), by = "no", all.x = TRUE)
xi[, `:=`(yld_tri = tri_incl_khis * dw_eff,
          yll_tri = pmax(`DALYs - Triangulated (higher of M1b, M7)` - `Morbidity cases - Triangulated (higher of M1b, M7)` * dw_eff, 0))]
xi[, daly_tri := yld_tri + yll_tri]
xi[, prev_tri := 1e5 * tri_incl_khis / population]
setorder(xi, no, county, Year, gender, age_band)

# renaming to the Ommaya-style columns
bod_county <- xi[, .(
  Intervention = intervention, Specialty = specialty, `ICD-11 codes (conditions)` = codes, county, Year, gender, `Age band` = age_band,
  pop_total = population,
  cases_unadjusted = `Morbidity cases - Unadjusted`, method1_cases = `Morbidity cases - M1 Facility`, method2_cases = `Morbidity cases - M2 Catchment`,
  method3_cases = `Morbidity cases - M3 Bed capacity`, method_1b = `Morbidity cases - M1b Level 4-6`, moh718_cases = `Morbidity cases - M5 MOH 718`,
  bayesian_cases = `Morbidity cases - M7 Bayesian (median, 95% CrI)`, khis_aggregate_cases = KHIS_aggregate,
  triangulated_cases = tri_incl_khis, prevalence_per_100k = prev_tri,
  target_population_low = target_low, target_population = target, target_population_high = target_high,
  deaths_unadjusted = `Mortality deaths - Unadjusted`, method1_deaths = `Mortality deaths - M1 Facility`, method2_deaths = `Mortality deaths - M2 Catchment`,
  method3_deaths = `Mortality deaths - M3 Bed capacity`, method1b_deaths = `Mortality deaths - M1b Level 4-6`, moh718_deaths = `Mortality deaths - M5 MOH 718`,
  bayesian_deaths = `Mortality deaths - M7 Bayesian (median, 95% CrI)`, triangulated_deaths = `Mortality deaths - Triangulated (higher of M1b, M7)`,
  yld_triangulated = yld_tri, yll_triangulated = yll_tri, DALYs_triangulated = daly_tri,
  DALYs_unadjusted = `DALYs - Unadjusted`, DALYs_mtd1 = `DALYs - M1 Facility`, DALYs_mtd2 = `DALYs - M2 Catchment`, DALYs_mtd3 = `DALYs - M3 Bed capacity`,
  DALYs_mtd1b = `DALYs - M1b Level 4-6`, DALYs_mtd5 = `DALYs - M5 MOH 718`, DALYs_bayesian = `DALYs - M7 Bayesian (median, 95% CrI)`)]
keep0 <- bod_county[, rowSums(.SD != 0, na.rm = TRUE) > 0, .SDcols = patterns("cases|deaths|DALYs|target")]   # drop empty cells
bod_county <- bod_county[keep0]
rnd <- function(D, d = 2) { D <- copy(D); nm <- names(D)[sapply(D, is.double) & !names(D) %in% c("Year", "pop_total")]; for (j in nm) set(D, NULL, j, round(D[[j]], d)); D }

# National Summary (counties summed) and Annual Totals
sumcols <- setdiff(names(bod_county)[sapply(bod_county, is.numeric)], c("Year", "pop_total", "prevalence_per_100k"))
pop_nat <- pop_cell[, .(population = sum(population)), by = c("no", "Year", "gender", "age_band")]
nat_sum <- merge(bod_county[, c(list(Intervention = Intervention[1]), lapply(.SD, sum)), by = .(`ICD-11 codes (conditions)`, Year, gender, `Age band`), .SDcols = sumcols],
                 unique(bod_county[, .(Intervention, `ICD-11 codes (conditions)`)]), by = c("ICD-11 codes (conditions)", "Intervention"), all.x = TRUE)
nat_sum <- merge(nat_sum, unique(xi[, .(no, intervention)])[, .(Intervention = intervention, no)], by = "Intervention")
nat_sum <- merge(nat_sum, pop_nat, by.x = c("no", "Year", "gender", "Age band"), by.y = c("no", "Year", "gender", "age_band"), all.x = TRUE)
nat_sum[, prevalence_per_100k := 1e5 * triangulated_cases / population]
setcolorder(nat_sum, c("Intervention", "ICD-11 codes (conditions)", "Year", "gender", "Age band", "population"))
nat_sum[, no := NULL]; setorder(nat_sum, Intervention, Year, gender, `Age band`)
pop_year <- ref$population |> mutate(age_group = gsub("^<1$", "0 - 1", age_group)) |> filter(year_le %in% YEARS) |>
  distinct(county, sex, age_group, year_le, .keep_all = TRUE) |> group_by(Year = year_le) |> summarise(population = sum(population)) |> as.data.table()
yr_pop <- CJ(no = iv$no, Year = pop_year$Year)[pop_year, on = "Year"]   # national population by year (same for every condition)
annual <- merge(bod_county[, c(list(Intervention = Intervention[1]), lapply(.SD, sum)), by = .(`ICD-11 codes (conditions)`, Year), .SDcols = sumcols],
                unique(xi[, .(no, Intervention = intervention)]), by = "Intervention")
annual <- merge(annual, yr_pop, by = c("no", "Year"), all.x = TRUE); annual[, no := NULL]
annual[, prevalence_per_100k := 1e5 * triangulated_cases / population]
setcolorder(annual, c("Intervention", "ICD-11 codes (conditions)", "Year", "population")); setorder(annual, Intervention, Year)

# ---- 7. Summary by Method (national, 95% intervals) ------------------------------------------------
NL <- LL |> filter(level == "national", gid %in% ivg$gid) |> inner_join(ivg, by = "gid")
getm <- function(ms, src) NL |> filter(measure == ms, source == src) |> select(no, v = value, lo, hi)
mrow <- function(label, src) {
  out <- iv |> select(no, intervention) |> mutate(Method = label)
  for (cc in list(c("Cases", "cases", 0), c("Deaths", "deaths", 0), c("DALYs", "daly", 0), c("YLL", "yll", 0), c("YLD", "yld", 0),
                  c("DALYs per 100k", "daly_rate", 1), c("Prevalence per 100k", "prev_rate", 2), c("Mortality per 100k", "mort_rate", 2),
                  c("CFR (%)", "cfr", 2), c("ASR prevalence per 100k", "asr_prev", 2), c("ASR mortality per 100k", "asr_mort", 2), c("PAF (%)", "paf", 2))) {
    g <- getm(cc[2], src); out[[cc[1]]] <- fmt3(g$v[match(out$no, g$no)], g$lo[match(out$no, g$no)], g$hi[match(out$no, g$no)], as.numeric(cc[3]))
  }
  out
}
byM <- bind_rows(lapply(c(names(METH), "Triangulated"), function(m) mrow(
  if (m == "Triangulated") "Triangulated (higher of M1b and M7)" else METH[[m]], if (m == "Triangulated") "Triangulated" else SRC[[m]])))
khis_row <- summ |> transmute(no, intervention, Method = "KHIS aggregate (arthritis / cancer families only)", Cases = fmt(KHIS_aggregate))
tri_row  <- summ |> transmute(no, intervention, Method = "Triangulated incl. KHIS (higher of M1b, M7, KHIS) - used for population in need", Cases = fmt(Triangulated))
byM <- bind_rows(byM, khis_row, tri_row) |> arrange(no, match(Method, unique(Method))) |> select(-no) |> rename(Intervention = intervention)

# ---- 8. Metadata ----------------------------------------------------------------------------------
dwf <- list.files("Surgical_BoD/inputs_gs4", "^condition_dw_lookup", full.names = TRUE)[1]
dwl <- if (!is.na(dwf)) read.csv(dwf, check.names = FALSE, fileEncoding = "UTF-8-BOM") |> as_tibble() else tibble(no = integer())
dwt <- fread("Surgical_BoD/cache/gbd_disability_weights.csv", encoding = "UTF-8") |> as_tibble()
names(dwt)[1:7] <- c("sequela", "health_state", "lay", "dw_mean", "dw_lower", "dw_upper", "year")
dwt <- dwt |> mutate(health_state = str_squish(health_state), dw_mean = suppressWarnings(as.numeric(dw_mean))) |>
  filter(!is.na(dw_mean)) |> arrange(desc(suppressWarnings(as.numeric(year)))) |> distinct(health_state, .keep_all = TRUE)
val <- tryCatch(read.xlsx(list.files(RUN_DIR, "^Surgical_BoD_National_", full.names = TRUE)[1], "ICD validation") |> as_tibble(), error = function(e) NULL)
meta <- iv |> left_join(dwl |> select(any_of(c("no", "health_state", "duration_years", "rr"))), by = "no") |>
  left_join(dwt |> select(health_state, dw_mean), by = "health_state") |>
  left_join(conds_txt, by = "no") |>
  left_join(if (!is.null(val)) val |> group_by(no) |> summarise(
    icd_review = paste(unique(na.omit(review[review != ""])), collapse = " | "),
    icd_excluded = paste(unique(code[status == "not in ICD-11 list - excluded"]), collapse = "; "), .groups = "drop") else tibble(no = integer()), by = "no") |>
  transmute(Intervention = intervention, Specialty = specialty, Complexity = complexity, `Condition (sheet)` = condition,
            `ICD-11 as entered in sheet` = icd_listed, `ICD-11 codes analysed` = codes, `Codes excluded (not in ICD-11)` = icd_excluded,
            `ICD review notes` = icd_review, `GBD health state` = health_state, `Disability weight` = dw_mean,
            `Duration (years)` = duration_years, `RR for PAF` = rr)
meta_general <- tibble(Item = c("Analysis type", "Methods applied", "Data source", "KHIS aggregate", "Triangulation", "Nested codes", "Population in need", "Overall population",
                                "Target population", "SHA registration", "YLD formula", "YLL formula", "DALY formula", "ASR method", "CI method", "Caveats"),
  Details = c("Burden of Disease: cases, prevalence, YLD, YLL, DALYs, CFR, ASR, PAF with 95% intervals; by county, year, sex and age band",
    "M0 Unadjusted | M1 Facility weighting | M2 Catchment population | M3 Bed capacity | M1b Level 4-6 reporting rate | M5 MOH 718 inpatient reporting rate | M7 Bayesian hierarchical (INLA BYM2) | KHIS aggregate",
    "DHIS2 M&M tracker (2022-2025), KHIS aggregates (arthritis & joint pains 2017-2026; new cancer patients), CEMA warehouse population and life tables, GBD disability weights",
    "County-year KHIS total x code share of tracker records in its family x tracker sex / age distribution. Available only for conditions in the arthritis (osteoarthritis and inflammatory arthropathies, Level 4) and neoplasm families; none for other conditions. The cancer extract under-reports 2024-2026.",
    "Per ICD-11 code the higher of M1b, M7 and KHIS aggregate (CFG$tri_sources); the selected source is named in 'Populations by ICD-11'",
    "A code that is a prefix of another listed code (e.g. NC72 and NC72.2) is reduced by its child codes before triangulation, so no record is counted twice",
    "Annual cases of the listed ICD-11 codes (triangulated incl. KHIS), summed over the codes",
    "All tracker records in the same ICD-11 Level 5 group (Level 4 if blank) as any listed code, M1b-weighted annual mean 2022-2025, or the KHIS family estimate of the group when higher",
    "In need x proportion needing surgery x share receiving this procedure (low / best / high); proportions from proportion_needing_surgery_by_icd11.csv, graded C-D (indirect literature or clinical judgement); codes without an estimate use a generic 30% (20%-50%) placeholder marked grade E",
    sprintf("Target x %.2f (ratio of 'Adjusting for the SHA registration' to 'Target population number' in the sheet)", SHA_REG),
    "Cases x disability weight x duration (1 year)", "Deaths x remaining life expectancy (county, year, age group, sex; CEMA warehouse life tables)", "YLD + YLL",
    "Direct standardisation, Kenya 2022-2025 age distribution as the standard population (Fay-Feuer intervals)",
    "Methods 1-6: exact Poisson; M7: 95% credible interval; CFR: Clopper-Pearson",
    "Tracker = inpatient attendance at reporting facilities; KHIS covers a broader category than the listed codes; county and age rows from the Bayesian model need not add exactly to the national figure; YLD / YLL / DALYs in the county tab use the effective disability weight of the M1b estimate."))

# ---- 9. Populations (51): the columns of the Google Sheet -------------------------------------------
sheet_cols <- summ |> transmute(
  No = no, `Intervention name` = intervention, Specialty = specialty, Complexity = complexity, `ICD-Code (analysed)` = codes,
  `Population overall (cases/yr)` = round(overall_cases), `Overall - source` = overall_source, `Overall - groups` = overall_groups,
  `Population in need (cases/yr, triangulated incl. KHIS)` = round(Triangulated), `In need - source(s)` = tri_sources,
  `In need as % of overall` = round(in_need_pct_of_overall, 1),
  `Target population number (best)` = round(target, 1), `Target - low` = round(target_low, 1), `Target - high` = round(target_high, 1),
  `Target as % of in need` = round(target_pct_of_in_need, 1),
  `Adjusting for the SHA registration (best)` = round(target_sha, 1), `SHA-adjusted - low` = round(target_low_sha, 1), `SHA-adjusted - high` = round(target_high_sha, 1),
  `Unadjusted` = round(Unadjusted), `M1 Facility` = round(M1), `M2 Catchment` = round(M2), `M3 Bed capacity` = round(M3),
  `M1b Level 4-6` = round(M1b), `M5 MOH 718` = round(M5), `M7 Bayesian` = round(M7), `KHIS aggregate` = round(KHIS_aggregate))
by_code <- cn |> transmute(No = no, Intervention = intervention, `ICD-11` = code, Condition = str_remove(label, " \\[.*"),
  `Unadjusted` = round(Unadjusted, 1), `M1 Facility` = round(M1, 1), `M2 Catchment` = round(M2, 1), `M3 Bed capacity` = round(M3, 1),
  `M1b Level 4-6` = round(M1b, 1), `M5 MOH 718` = round(M5, 1), `M7 Bayesian` = round(M7, 1), `KHIS aggregate` = round(KHIS_aggregate, 1),
  `Triangulated (in need)` = round(Triangulated, 1), `Selected source` = tri_source,
  `Proportion needing surgery - low` = pl, `- best` = pb, `- high` = ph, `Procedure share - low` = sl, `- best` = sb, `- high` = sh,
  `Target - low` = round(target_low, 1), `Target - best` = round(target, 1), `Target - high` = round(target_high, 1),
  `Evidence grade` = grade, `Proportion basis` = prop_basis, `Proportion source / note` = basis)

# ---- 10. write ---------------------------------------------------------------------------------------------
wb <- createWorkbook()
hs <- createStyle(textDecoration = "bold", fgFill = "#084887", fontColour = "#FFFFFF", wrapText = TRUE, valign = "center")
add <- function(nm, d, widths = "auto") {
  d <- as.data.frame(d); addWorksheet(wb, nm); writeData(wb, nm, d, headerStyle = hs)
  setColWidths(wb, nm, cols = seq_len(ncol(d)), widths = widths); freezePane(wb, nm, firstRow = TRUE)
  addStyle(wb, nm, createStyle(numFmt = "#,##0.##"), rows = 2:(nrow(d) + 1), cols = which(sapply(d, is.numeric) & !names(d) %in% c("Year", "No")), gridExpand = TRUE, stack = TRUE)
}
add("Populations (51)", sheet_cols); add("Populations by ICD-11", by_code)
add("BoD (County)", rnd(bod_county)); add("National Summary", rnd(nat_sum)); add("Annual Totals", rnd(annual, 1))
add("Summary by Method", byM); add("Metadata", meta); add("Metadata - general", meta_general, c(24, 150))
saveWorkbook(wb, OUT_FILE, overwrite = TRUE)
saveRDS(list(summ = summ, cn = cn, cells = cellsum), file.path(RUN_DIR, "gs4_populations_data.rds"))
cat("Written:", OUT_FILE, "\n")
options(width = 230)
print(as.data.frame(sheet_cols[, c(1, 2, 6, 9, 12, 13, 14)] |> mutate(`Intervention name` = substr(`Intervention name`, 1, 38))))
