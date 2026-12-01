# =============================================================================
# 05_bod_methods.R — Reusable case-estimation methods (M1–M5)
# =============================================================================

# --- Aggregate disease records by standard strata --------------------------
aggregate_by_strata <- function(df, extra_groups = NULL) {
  grp_vars <- c("county", "Year", "gender", "keph_level_name",
                "Age years categorical", "M&MCCoD  Reporting Mode",
                extra_groups)
  
  df |>
    mutate(number = 1) |>
    group_by(across(all_of(grp_vars))) |>
    summarise(cases = sum(number), .groups = "drop") |>
    mutate(`M&MCCoD  Reporting Mode` =
             standardise_reporting_mode(`M&MCCoD  Reporting Mode`))
}

# --- Apply one method given a weighting table -----------------------------
apply_method <- function(strata_df, weight_df, weight_col, pop_lookup) {
  weight_col_sym <- rlang::sym(weight_col)
  
  strata_df |>
    left_join(weight_df, by = intersect(names(strata_df), names(weight_df))) |>
    mutate(cases_weighted = round(safe_div(cases, !!weight_col_sym), 0)) |>
    group_by(county, gender, `Age years categorical`, Year,
             `M&MCCoD  Reporting Mode`) |>
    summarise(
      cases_total           = sum(cases,         na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) |>
    left_join(pop_lookup, by = POP_KEYS)
}

message("[05_bod_methods.R] BoD method functions loaded.")

