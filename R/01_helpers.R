# =============================================================================
# 01_helpers.R — Reusable helper functions for all BoD analyses
# =============================================================================

# --- Safe division: returns 0 instead of Inf / NaN ---------------------------
safe_div <- function(num, den) {
  ifelse(is.na(den) | den == 0, 0, num / den)
}

# --- Standardise reporting mode ---------------------------------------------
standardise_reporting_mode <- function(x) {
  case_when(
    x %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
    TRUE ~ x
  )
}

# --- Standardise county names ----------------------------------------------
fix_county_names <- function(x) {
  case_when(
    x %in% c("Elgeyo-\n Marakwet", "Elgeyo-\nMarakwet",
             "Elgeyo \nMarakwet")            ~ "Elgeyo Marakwet",
    x == "Tharaka-Nithi"                     ~ "Tharaka Nithi",
    x == "Taita-Taveta"                      ~ "Taita Taveta",
    x == "Trans-Nzoia"                       ~ "Trans Nzoia",
    x == "Nairobi City"                      ~ "Nairobi",
    x == "Muranga"                           ~ "Murang'a",
    TRUE                                     ~ x
  )
}

# --- Standardise age groups -------------------------------------------------
fix_age_groups <- function(x) {
  case_when(
    x %in% c("1-2", "3-4")                     ~ "1-4",
    x == "<1"                                   ~ "0 - 1",
    x %in% c("80-84","85-89","90-94","95+")     ~ "80+",
    TRUE                                        ~ x
  )
}

# --- Build standardised population lookup ----------------------------------
build_pop_lookup <- function(pop_df) {
  pop_df |>
    dplyr::group_by(county, year_le, age_group, sex) |>
    dplyr::summarise(pop = sum(population, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(county = fix_county_names(county))
}

# --- Validation: confirm no Inf or NaN remain ------------------------------
check_no_inf_nan <- function(df, label = "dataset") {
  has_inf <- any(sapply(df, function(x) any(is.infinite(x), na.rm = TRUE)))
  has_nan <- any(sapply(df, function(x) any(is.nan(x),     na.rm = TRUE)))
  if (has_inf) stop(label, ": contains Inf values.")
  if (has_nan) stop(label, ": contains NaN values.")
  message(label, ": PASSED — no Inf or NaN detected.")
  invisible(TRUE)
}

# --- Shared join key vectors -----------------------------------------------
STRATA_KEYS <- c("county", "Year", "gender",
                 "Age years categorical", "M&MCCoD  Reporting Mode")

POP_KEYS <- c(
  "county",
  "Year"                  = "year_le",
  "Age years categorical" = "age_group",
  "gender"                = "sex"
)

message("[01_helpers.R] Helper functions loaded.")

# A facility weight is the share of the true count that the records represent, so it
# must lie in (0, 1]. A missing or zero weight leaves the record as reported (it was
# previously deleted); a weight above 1 is capped (it previously shrank the count).
bod_w <- function(w) ifelse(is.na(w) | w <= 0, 1, pmin(w, 1))
