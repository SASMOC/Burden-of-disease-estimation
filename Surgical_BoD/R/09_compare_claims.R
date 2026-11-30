# =============================================================================
# 09_compare_claims.R - seven methods side by side and against SHA claims
# =============================================================================
# Methods: Unadjusted, M1, M2, M3, M1b, M5 (tracker weighting), Method 7 =
# Bayesian hierarchical model (INLA BYM2), Median M1-M5, and Triangulated = highest of
# M1b and M7 (KHIS aggregate when available); claims compared alongside.
# Claims:
#   SHA-19 surgical episodes per intervention (exploded claims, Oct 2024 -
#     Jul 2026, annualised x 12/22) = people who actually received the surgery.
#   SHA3 condition claims (Mar-Dec 2025, annualised x 12/9) = distinct patients
#     with the mapped ICD-11 condition seen at SHA-paying facilities (mostly
#     primary care) - a claims-based count of people with the condition.
# Comparisons: national (per intervention / specialty / all), county (rates per
# 100,000 and Spearman correlation across counties), sex shares and age profile.
# =============================================================================

safe_rho <- function(a, b) {
  ok <- is.finite(a) & is.finite(b)
  if (sum(ok) < 3 || sd(a[ok]) == 0 || sd(b[ok]) == 0) return(NA_real_)
  suppressWarnings(cor(a[ok], b[ok], method = "spearman"))
}

compare_with_claims <- function(inp, grp, bod, att) {
  stamp <- format(Sys.Date(), "%Y%m%d"); od <- CFG$out_dir; cdir <- file.path(od, "charts")
  L <- bod$long
  srcs <- c("Claims_SHA3", "Claims_SHA19", METHODS, "Bayesian", "Median_M1_M5", "Triangulated")
  src_lab <- c(Claims_SHA3 = "Claims SHA3 (condition patients)", Claims_SHA19 = "Claims SHA-19 (surgeries)",
               Unadjusted = "Unadjusted", M1_Facility = "M1 Facility", M2_Catchment = "M2 Catchment",
               M3_BedCapacity = "M3 Bed capacity", M1b_Level4_6 = "M1b Level 4-6", M5_MOH718 = "M5 MOH 718",
               Bayesian = "M7 Bayesian hierarchical", Median_M1_M5 = "Median M1-M5",
               Triangulated = "Triangulated (higher of M1b, M7)")
  TRI_LAB <- src_lab[["Triangulated"]]
  f3 <- 12 / CFG$sha3_months
  sha_nat <- if (!is.null(att$sha)) as_tibble(att$sha$national) |> transmute(gid, sha3_patients_yr = sha_patients * f3) else tibble(gid = character(), sha3_patients_yr = numeric())
  surg <- grp$groups |> filter(group_type == "Intervention") |>
    left_join(inp$map |> dplyr::select(no, sha_episodes), by = "no") |>
    transmute(gid, sha19_episodes_yr = sha_episodes * 12 / CFG$sha_months)

  # ---- 1. national: every method, both outcomes, vs claims --------------------
  nat <- L |> filter(level == "national", measure %in% c("cases", "deaths"), source %in% srcs) |>
    mutate(col = paste0(if_else(measure == "cases", "Morbidity (cases/yr) - ", "Mortality (deaths/yr) - "), src_lab[source])) |>
    dplyr::select(gid, group_type, label, specialty, col, value) |>
    pivot_wider(names_from = col, values_from = value) |>
    left_join(surg, by = "gid") |> left_join(sha_nat, by = "gid")
  tri <- L |> filter(level == "national", measure == "cases", source == "Triangulated") |> dplyr::select(gid, tri = value)
  bay <- L |> filter(level == "national", measure == "cases", source == "Bayesian") |> dplyr::select(gid, bay = value)
  rng <- L |> filter(level == "national", measure == "cases", source %in% c(ADJ_METHODS, "Bayesian")) |>
    group_by(gid) |> summarise(spread = max(value) / pmax(min(value), 1))
  nat <- nat |> left_join(tri, by = "gid") |> left_join(bay, by = "gid") |> left_join(rng, by = "gid") |>
    mutate(`SHA-19 surgeries as % of triangulated morbidity` = round(100 * sha19_episodes_yr / tri, 1),
           `SHA-19 surgeries as % of Bayesian morbidity` = round(100 * sha19_episodes_yr / bay, 1),
           `SHA3 condition patients as % of triangulated morbidity` = round(100 * sha3_patients_yr / tri, 1),
           `Bayesian / triangulated` = round(bay / tri, 2),
           `Method spread (max/min of M1-M5, M7)` = round(spread, 1),
           `Review flag: broad condition definition` = if_else(
             !is.na(sha19_episodes_yr) & `Mortality (deaths/yr) - Unadjusted` > pmax(100, sha19_episodes_yr),
             "Tracker deaths exceed SHA surgeries - ICD set may cover the whole medical condition, not the surgical subset", ""),
           `Agreement flag` = case_when(is.na(bay) ~ "Bayesian not modelled",
                                        bay / tri > 1.5 | bay / tri < 0.67 ~ "Bayesian and triangulated differ >50%",
                                        TRUE ~ "Consistent")) |>
    rename(`SHA-19 surgical episodes/yr` = sha19_episodes_yr, `SHA3 condition patients/yr` = sha3_patients_yr) |>
    dplyr::select(-tri, -bay, -spread)

  # ---- 2. county: tracker estimates vs SHA3 patients -------------------------
  cty_sha <- if (!is.null(att$sha)) as_tibble(att$sha$county) |> filter(!is.na(county)) |>
    transmute(gid, county, sha3_patients_yr = sha_patients * f3) else NULL
  cty <- L |> filter(level == "county", measure %in% c("cases", "deaths"),
                     source %in% c("Unadjusted", "Triangulated", "Bayesian"), county != "Unknown") |>
    mutate(col = paste0(if_else(measure == "cases", "Morbidity", "Mortality"), " - ", src_lab[source])) |>
    dplyr::select(gid, group_type, label, county, population, col, value) |>
    pivot_wider(names_from = col, values_from = value)
  if (!is.null(cty_sha)) cty <- cty |> left_join(cty_sha, by = c("gid", "county")) |>
    mutate(`SHA3 patients/yr per 100,000` = 1e5 * sha3_patients_yr / population)
  for (s in c("Triangulated", "Bayesian")) {
    cn <- paste0("Morbidity - ", src_lab[[s]])
    if (cn %in% names(cty)) cty[[paste0("Morbidity per 100,000 - ", src_lab[[s]])]] <- 1e5 * cty[[cn]] / cty$population
  }
  cor_tbl <- NULL
  if (!is.null(cty_sha)) {
    rate_cols <- grep("^Morbidity per 100,000", names(cty), value = TRUE)
    cor_tbl <- cty |> group_by(gid, group_type, label) |>
      summarise(counties = sum(!is.na(sha3_patients_yr)),
                across(all_of(rate_cols), ~ safe_rho(.x, `SHA3 patients/yr per 100,000`),
                       .names = "Spearman rho vs SHA3: {.col}"), .groups = "drop") |>
      mutate(across(starts_with("Spearman"), ~ round(.x, 2)))
  }

  # ---- 3. sex and age profile: tracker vs SHA3 ---------------------------------
  sexp <- L |> filter(level == "sex", measure == "cases", source %in% c("Triangulated", "Bayesian"), gender %in% c("female", "male")) |>
    group_by(gid, source) |> summarise(pct_female = round(100 * sum(value[gender == "female"]) / sum(value), 1), .groups = "drop") |>
    mutate(source = paste("% female -", src_lab[source])) |> pivot_wider(names_from = source, values_from = pct_female)
  if (!is.null(att$sha)) sexp <- sexp |> left_join(
    as_tibble(att$sha$sex) |> filter(gender %in% c("female", "male")) |> group_by(gid) |>
      summarise(`% female - SHA3 claims` = round(100 * sum(sha_patients[gender == "female"]) / sum(sha_patients), 1)), by = "gid")
  agep <- L |> filter(level == "age_band", measure == "cases", source == "Bayesian") |>
    group_by(gid) |> mutate(share = value / sum(value)) |> ungroup() |>
    transmute(gid, age_band, `Share of cases - M7 Bayesian` = round(100 * share, 1))
  if (!is.null(att$sha)) agep <- full_join(agep,
    as_tibble(att$sha$age_band) |> filter(age_band != "Unknown") |> group_by(gid) |>
      mutate(`Share of patients - SHA3 claims` = round(100 * sha_patients / sum(sha_patients), 1)) |> ungroup() |>
      dplyr::select(gid, age_band, `Share of patients - SHA3 claims`), by = c("gid", "age_band"))
  lab <- grp$groups |> dplyr::select(gid, group_type, label)
  sexp <- lab |> inner_join(sexp, by = "gid"); agep <- lab |> inner_join(agep, by = "gid") |> arrange(gid, age_band)

  # ---- charts -------------------------------------------------------------------
  top <- nat |> filter(group_type == "Intervention") |>
    slice_max(.data[[paste0("Morbidity (cases/yr) - ", TRI_LAB)]], n = 20) |> pull(gid)
  p1 <- L |> filter(level == "national", measure == "cases", gid %in% top, source %in% srcs) |>
    dplyr::select(gid, label, source, value) |>
    mutate(source = factor(src_lab[source], levels = src_lab),
           label = fct_reorder(str_trunc(label, 50), value, .fun = max)) |>
    ggplot(aes(value, label, colour = source, shape = source)) + geom_point(size = 2.3, alpha = 0.85) +
    scale_shape_manual(values = c(15, 4, rep(16, 6), 17, 1, 18), name = NULL, drop = FALSE) +
    scale_colour_manual(values = c("#e3a33b", "#b35806", "grey60", "#6baed6", "#4292c6", "#2171b5", "#08519c",
                                   "#9ecae1", "#c8553d", "grey30", "#1b7837"), name = NULL, drop = FALSE) +
    scale_x_log10(labels = comma) +
    labs(title = "Morbidity (target population/yr): claims vs Methods 1-7 and the triangulated estimate",
         subtitle = "Top 20 interventions by triangulated estimate (higher of M1b and M7); log scale", x = "Per year (log scale)", y = NULL) +
    theme_bod + theme(legend.position = "right")
  ggsave(file.path(cdir, "methods_vs_claims.png"), p1, width = 12, height = 8, dpi = 150, bg = "white")
  if (!is.null(cty_sha)) {
    yv <- if ("Morbidity per 100,000 - M7 Bayesian hierarchical" %in% names(cty)) "Morbidity per 100,000 - M7 Bayesian hierarchical" else paste0("Morbidity per 100,000 - ", TRI_LAB)
    p2 <- cty |> filter(gid == "ALL") |>
      ggplot(aes(`SHA3 patients/yr per 100,000`, .data[[yv]], label = county)) +
      geom_point(colour = "#2a78b5", size = 2) + geom_text(size = 2.6, vjust = -0.7, check_overlap = TRUE) +
      geom_smooth(method = "lm", se = FALSE, colour = "grey50", linewidth = 0.5, formula = y ~ x) +
      scale_x_continuous(labels = comma) + scale_y_continuous(labels = comma) +
      labs(title = "All surgical conditions by county: tracker estimate vs SHA claims",
           x = "SHA3 patients with the conditions per 100,000 (annualised)", y = yv) + theme_bod
    ggsave(file.path(cdir, "county_tracker_vs_sha.png"), p2, width = 9, height = 7, dpi = 150, bg = "white")
  }

  # ---- workbook -------------------------------------------------------------------
  wb <- createWorkbook()
  addWorksheet(wb, "Read me")
  writeData(wb, "Read me", tibble(Item = c("Methods", "Outcomes", "SHA-19 surgical claims", "SHA3 condition claims",
                                           "Coverage ratios", "Agreement", "County correlation", "Caveat"),
    Explanation = c(
      "M1-M5 and Unadjusted (tracker weighting), M7 Bayesian hierarchical model (INLA BYM2: age band + sex + year + county spatial effect), Triangulated = median of M1-M5.",
      "Morbidity = cases per year (target population); Mortality = deaths per year. YLD/YLL/DALYs in the National and County workbooks.",
      sprintf("Patient episodes per intervention, Oct 2024-Jul 2026, annualised x 12/%d: people who received the surgery.", CFG$sha_months),
      sprintf("Distinct patients with the mapped ICD-11 condition, SHA3.parquet Mar-Dec 2025 (mostly primary care), annualised x 12/%d.", CFG$sha3_months),
      "SHA-19 surgeries as % of morbidity = share of the estimated target population that SHA paid surgery for (an access/coverage indicator; >100% means the ICD mapping is narrower than the SHA case mix or the tracker under-captures).",
      "Bayesian / triangulated ratio; flagged when they differ by more than 50%.",
      "Spearman correlation across counties between tracker-based morbidity per 100,000 and SHA3 patients per 100,000.",
      "Different windows, populations (SHA members vs all) and settings (inpatient tracker vs mostly outpatient SHA3) - compare patterns, not exact levels.")),
    headerStyle = HS)
  setColWidths(wb, "Read me", 1:2, c(26, 140))
  embed_charts(wb, "Charts", cdir, list(methods_vs_claims = c(12, 8), county_tracker_vs_sha = c(9, 7)),
               intersect(c("methods_vs_claims", "county_tracker_vs_sha"), str_remove(list.files(cdir), "\\.png$")))
  add_tab(wb, "National methods vs claims", nat, 18, 3)
  add_tab(wb, "County vs SHA3", cty, 16, 4)
  if (!is.null(cor_tbl)) add_tab(wb, "County correlation", cor_tbl, 18, 3)
  add_tab(wb, "Sex profile", sexp, 18, 3)
  add_tab(wb, "Age profile", agep, 16, 4)
  f <- file.path(od, paste0("Surgical_BoD_Methods_vs_Claims_", stamp, ".xlsx")); add_notes_tab(wb); saveWorkbook(wb, f, overwrite = TRUE)
  cat("  saved:", f, "\n")
  invisible(list(national = nat, county = cty, cor = cor_tbl))
}
