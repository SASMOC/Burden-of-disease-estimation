# =============================================================================
# 03_six_methods.R - analysis groups and the six case-estimation methods
# =============================================================================
# Groups
#   Intervention                - each of the 534 SHA surgical interventions
#   Specialty (deduplicated)    - union of the conditions of a specialty's interventions
#   All surgical conditions     - union of every mapped condition
# In deduplicated groups each tracker record counts once; its disability weight
# is that of the intervention whose ICD-11 code matches the record most
# specifically (longest code prefix; mean if tied).
#
# Methods (identical to the project's disease scripts): cases_m = round(cases / w)
# per stratum (county, Year, gender, KEPH level, age group, mode), with
#   M1 w = weights_by_facility (county x KEPH)   M2 w = weight_by_catchment_pop (county x KEPH)
#   M3 w = weght_by_bedcapacity (county)         M1b w = weights by_level_4_6 (county)
#   M5 w = MOH 718 reporting rate / 100 (county x year); missing weight -> 0 (as in safe_div)
# YLL = deaths_m x remaining life expectancy (county, year, age group, sex).
# Results keep county, year, sex, age group and KEPH level of the reporting facility.
# =============================================================================

build_groups <- function(inp, dw) {
  map <- inp$map; codes <- inp$codes
  fcs <- unique(c(inp$trk$Final_Code, if (!is.null(inp$sha)) inp$sha$icd))

  # every (intervention, matched code, Final_Code) with prefix length for specificity
  hits <- codes |>
    mutate(Final_Code = map(icd, ~ fcs[startsWith(fcs, .x)])) |>
    unnest(Final_Code) |>
    mutate(spec = nchar(icd)) |>
    left_join(dw |> transmute(no, dw = dw_mean * duration_years,
                              dw_lo = dw_lower * duration_years, dw_hi = dw_upper * duration_years),
              by = "no")

  iv <- map |> filter(is_intervention)
  g_int <- iv |> transmute(gid = paste0("I", str_pad(no, 3, pad = "0")), group_type = "Intervention",
                           label = intervention, no, specialty)
  g_spec <- iv |> distinct(specialty) |> filter(!is.na(specialty)) |>
    transmute(gid = paste0("S_", make.names(specialty)), group_type = "Specialty (deduplicated)",
              label = paste0("All ", specialty, " conditions"), no = NA_integer_, specialty)
  g_all <- tibble(gid = "ALL", group_type = "All surgical conditions (deduplicated)",
                  label = "All surgical conditions", no = NA_integer_, specialty = NA_character_)
  groups <- bind_rows(g_all, g_spec, g_int)

  best <- function(h) h |>                     # most specific match per Final_Code
    group_by(Final_Code) |> filter(spec == max(spec)) |>
    summarise(dw = mean(dw), dw_lo = mean(dw_lo), dw_hi = mean(dw_hi), .groups = "drop")
  mem <- bind_rows(
    hits |> group_by(no, Final_Code) |> summarise(dw = first(dw), dw_lo = first(dw_lo), dw_hi = first(dw_hi), .groups = "drop") |>
      transmute(gid = paste0("I", str_pad(no, 3, pad = "0")), Final_Code, dw, dw_lo, dw_hi),
    hits |> left_join(iv |> dplyr::select(no, specialty), by = "no") |> filter(!is.na(specialty)) |>
      group_by(specialty) |> group_modify(~ best(.x)) |> ungroup() |>
      transmute(gid = paste0("S_", make.names(specialty)), Final_Code, dw, dw_lo, dw_hi),
    best(hits) |> mutate(gid = "ALL")
  )
  # optional: one group per (intervention, ICD-11 code) = per condition
  if (isTRUE(CFG$condition_level)) {
    icdn <- load_icd_list() |> transmute(icd = str_to_lower(code), oname = name)
    cn <- if (exists("PKG_VALIDATION")) PKG_VALIDATION |> filter(status == "valid") |>
      transmute(no, icd = str_to_lower(code), cname = condition_for_code) else tibble(no = integer(), icd = character(), cname = character())
    cl <- codes |> left_join(cn, by = c("no", "icd")) |> left_join(icdn, by = "icd") |>
      group_by(no) |> mutate(k = row_number()) |> ungroup() |>
      left_join(iv |> dplyr::select(no, intervention, specialty), by = "no") |>
      mutate(gid = sprintf("C%03d_%02d", no, k),
             label = paste0(coalesce(cname, oname, toupper(icd)), " [", toupper(icd), "] - ", intervention))
    groups <- bind_rows(groups, cl |> transmute(gid, group_type = "Condition", label, parent_no = no,
                                                icd_code = toupper(icd), specialty) |> mutate(no = NA_integer_))
    mem <- bind_rows(mem, hits |> inner_join(cl |> dplyr::select(no, icd, gid), by = c("no", "icd")) |>
                       distinct(gid, Final_Code, .keep_all = TRUE) |> dplyr::select(gid, Final_Code, dw, dw_lo, dw_hi))
  }
  # signature of each group's Final_Code set (interventions sharing it are modelled once)
  sig <- mem |> filter(Final_Code %in% inp$trk$Final_Code) |>
    group_by(gid) |> summarise(sig = rlang::hash(sort(Final_Code)), .groups = "drop")
  groups <- groups |> left_join(sig, by = "gid")
  cat("  groups:", nrow(groups), "(", sum(groups$group_type == "Intervention"), "interventions,",
      sum(groups$group_type == "Specialty (deduplicated)"), "specialties + all,",
      sum(groups$group_type == "Condition"), "conditions ) | distinct condition sets:",
      n_distinct(groups$sig, na.rm = TRUE), "\n")
  list(groups = groups, mem = as.data.table(mem))
}

method_multipliers <- function(inp) {
  w <- inp$weights
  list(
    fac = w |> transmute(county, keph_level_name = `Keph level`, M1_Facility = sdiv(1, weights_by_facility),
                         M2_Catchment = sdiv(1, weight_by_catchment_pop)),
    cty = w |> group_by(county) |>
      summarise(M3_BedCapacity = sdiv(1, first(na.omit(weght_by_bedcapacity))),
                M1b_Level4_6 = sdiv(1, first(na.omit(`weights by_level_4_6`)))),
    moh = inp$moh718 |> transmute(county, Year = as.numeric(year), M5_MOH718 = sdiv(1, rate1 / 100))
  )
}

run_six_methods <- function(inp, grp) {
  mult <- method_multipliers(inp)
  le <- inp$pop |> dplyr::select(county, Year, gender, age_group, life_expectancy)
  le_cy <- le |> group_by(county, Year) |> summarise(le_cy = median(life_expectancy, na.rm = TRUE))
  le_y  <- le |> group_by(Year) |> summarise(le_y = median(life_expectancy, na.rm = TRUE))

  # strata of tracker records per Final_Code
  S <- as.data.table(inp$trk)[, .(n = .N), by = .(Final_Code, county, Year, gender, keph_level_name, age_group, mode)]
  S <- S |> as_tibble() |>
    left_join(mult$fac, by = c("county", "keph_level_name")) |>
    left_join(mult$cty, by = "county") |>
    left_join(mult$moh, by = c("county", "Year")) |>
    mutate(Unadjusted = 1, across(all_of(ADJ_METHODS), ~ replace_na(.x, 0))) |>
    left_join(le, by = c("county", "Year", "gender", "age_group")) |>
    left_join(le_cy, by = c("county", "Year")) |> left_join(le_y, by = "Year") |>
    mutate(le = coalesce(life_expectancy, le_cy, le_y)) |>
    dplyr::select(-life_expectancy, -le_cy, -le_y) |>
    as.data.table()

  # join every group's members to the strata
  J <- merge(grp$mem[, .(gid, Final_Code, dw)], S, by = "Final_Code", allow.cartesian = TRUE)
  # aggregate to the method stratum (Final_Code is not part of it), keeping the DW-weighted count
  J <- J[, .(n = sum(n), dwn = sum(n * dw)),
         by = c("gid", "county", "Year", "gender", "keph_level_name", "age_group", "mode", "le", METHODS)]
  per_method <- function(m) J[, .(method = m, v = round(n * get(m)), dwbar = dwn / n, le, mode, gid, county, Year,
                                    gender, age_group, keph_level_name)]
  summ <- function(d, by) d[, .(cases  = sum(v[mode == "Morbidity"]),
                                deaths = sum(v[mode == "Mortality"]),
                                yld    = sum((v * dwbar)[mode == "Morbidity"]),
                                yll    = sum((v * le)[mode == "Mortality"])), by = by]
  main <- rbindlist(lapply(METHODS, function(m) summ(per_method(m), c("gid", "county", "Year", "gender", "age_group", "method"))))
  keph <- rbindlist(lapply(METHODS, function(m) summ(per_method(m), c("gid", "keph_level_name", "method"))))
  main[is.na(county), county := "Unknown"]
  main[is.na(gender) | !gender %in% c("female", "male"), gender := "unknown"]
  main[is.na(age_group), age_group := "Unknown"]
  keph[is.na(keph_level_name), keph_level_name := "Unknown"]
  rm(J); gc()
  cat("  six-method rows: main (group x county x year x sex x age x method)", nrow(main),
      "| KEPH", nrow(keph), "\n")
  list(main = as_tibble(main), keph = as_tibble(keph))
}
