# =============================================================================
# Arthritis and joint pain - burden of disease from the KHIS aggregate
# =============================================================================
# KHIS aggregate (county x year totals of "Arthritis, joint pains etc.") is split
# into hip osteoarthritis / knee osteoarthritis / other arthropathies, and by sex
# and age, using the distribution of the M&M tracker records whose ICD-11 Level 3
# is Arthropathies. Burden (cases, deaths, YLD, YLL, DALY, rates per 100,000) is
# then computed with the same conventions as the surgical BoD pipeline.
#
#   cases(county, year, group, sex, age) = KHIS_total(county, year) x P(group, sex, age)
#   P(.)    : tracker morbidity records, Level 3 Arthropathies, 2022-2025,
#             weighted by the county Level 4-6 facility weight (method M1b)
#   deaths  : tracker mortality records, M1b-weighted, by county, year, group, sex, age
#   YLD     = cases x disability weight x duration (1 year)
#   YLL     = deaths x remaining life expectancy (county, year, age group, sex)
#   DALY    = YLD + YLL
#
# Run from the project root:  source("Surgical_BoD/arthritis_khis_bod.R")
# =============================================================================

source("R/00_setup.R"); source("R/01_helpers.R"); source("R/04_load_reference.R")
suppressMessages({ library(dplyr); library(tidyr); library(stringr); library(readxl); library(data.table); library(openxlsx) })

# ---- settings ---------------------------------------------------------------
AGG_FILE   <- "Surgical_BoD/Arthrities_jointpain.xls"
POP_FILE   <- "Surgical_BoD/cache/population_warehouse.csv"
WEIGHTS    <- "Data for analysis HBTAP/Burden of Disease Analysis - facilityweights.csv"
OUT_FILE   <- file.path("Outputs", paste0("Arthritis_jointpain_BoD_", format(Sys.Date(), "%Y%m%d"), ".xlsx"))
YEARS      <- 2022:2025                       # years with tracker, population and life table
# GBD 2023 disability weights, "Musculoskeletal problems, lower limbs, moderate" (mean, lower, upper)
DW <- tibble(group = c("Hip osteoarthritis", "Knee osteoarthritis", "Other arthropathies"),
             dw = 0.08, dw_lo = 0.05, dw_hi = 0.11, duration = 1)

ckey <- function(x) str_to_lower(str_replace_all(x, "[^A-Za-z]", ""))
sdiv <- function(n, d) ifelse(is.na(d) | d == 0, 0, n / d)
age_band <- function(a) case_when(
  a %in% c("0 - 1", "1-4") ~ "00-04", a %in% c("5-9", "10-14") ~ "05-14",
  a %in% c("15-19", "20-24", "25-29") ~ "15-29", a %in% c("30-34", "35-39", "40-44") ~ "30-44",
  a %in% c("45-49", "50-54", "55-59") ~ "45-59", !is.na(a) ~ "60+")
fix_trk_age <- function(x) case_when(
  x %in% c("1-2", "3-4") ~ "1-4", x == "<1" ~ "0 - 1",
  x %in% c("80-84", "85-89", "90-94", "95+") ~ "80+", TRUE ~ x)
fix_pop_age <- function(a) case_when(
  a == "<1" ~ "0 - 1", a == "4-Jan" ~ "1-4", a == "9-May" ~ "5-9", a == "14-Oct" ~ "10-14", TRUE ~ a)

# ---- 1. KHIS aggregate ------------------------------------------------------
ref <- load_reference_data(pop_path = POP_FILE)
pop <- ref$population |>
  mutate(age_group = fix_pop_age(age_group), county = fix_county_names(county), ck = ckey(county),
         gender = str_to_lower(sex)) |>
  filter(year_le %in% YEARS) |>
  distinct(county, ck, gender, age_group, year_le, .keep_all = TRUE) |>
  transmute(county, ck, Year = year_le, gender, age_group, population, life_expectancy)
cty <- pop |> distinct(ck, county)

agg <- suppressMessages(read_excel(AGG_FILE)) |>
  setNames(c("Year", "l1", "org", "unit", "khis_total")) |>
  mutate(Year = as.integer(Year), ck = ckey(str_remove(unit, " County$"))) |>
  left_join(cty, by = "ck")
stopifnot("KHIS counties not matched to the population table" = !anyNA(agg$county))
agg <- agg |> transmute(county, ck, Year, khis_total)
cat("KHIS aggregate:", nrow(agg), "county-years;", n_distinct(agg$county), "counties; years",
    paste(range(agg$Year), collapse = "-"), "\n")

# ---- 2. tracker: Level 3 Arthropathies ---------------------------------------
dfs <- readRDS("Cache/dfs_df_clean.rds")
fac <- ref$facilities_df |>
  mutate(code = as.character(code)) |> dplyr::select(code, fac_county = county)
trk <- dfs |>
  filter(grepl("arthropath", Level3, ignore.case = TRUE), Year %in% YEARS) |>
  mutate(`Organisation unit code` = as.character(`Organisation unit code`)) |>
  left_join(fac, by = c("Organisation unit code" = "code")) |>
  transmute(Year, Level5, Final_Code,
            mode   = if_else(`M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown"), "Mortality", "Morbidity"),
            gender = str_to_lower(gender),
            age_group = fix_trk_age(`Age years categorical`),
            county = fix_county_names(fac_county)) |>
  mutate(group = case_when(Level5 == "Osteoarthritis of hip"  ~ "Hip osteoarthritis",
                           Level5 == "Osteoarthritis of knee" ~ "Knee osteoarthritis",
                           TRUE ~ "Other arthropathies"),
         ck = ckey(county))
rm(dfs); gc()

w <- fread(WEIGHTS) |> as_tibble() |>
  group_by(county) |> summarise(w = first(na.omit(`weights by_level_4_6`))) |>
  mutate(ck = ckey(fix_county_names(county)), mult = sdiv(1, w)) |> dplyr::select(ck, mult)
trk <- trk |> left_join(w, by = "ck")

audit <- tibble(
  item = c("Arthropathy records, 2022-2025", "Morbidity records", "Mortality records",
           "Dropped: no county / weight", "Dropped: sex not female/male", "Dropped: age missing"),
  n = c(nrow(trk), sum(trk$mode == "Morbidity"), sum(trk$mode == "Mortality"),
        sum(is.na(trk$mult) | trk$mult == 0), sum(!trk$gender %in% c("female", "male")), sum(is.na(trk$age_group))))
trk <- trk |> filter(!is.na(mult), mult > 0, gender %in% c("female", "male"), !is.na(age_group))
print(audit)

# ---- 3. proportions ------------------------------------------------------------
morb <- trk |> filter(mode == "Morbidity")
p_group <- morb |> group_by(group) |> summarise(records = n(), weighted = sum(mult)) |>
  mutate(proportion = weighted / sum(weighted), proportion_unweighted = records / sum(records))
p_cell <- morb |> group_by(group, gender, age_group) |> summarise(wt = sum(mult), records = n()) |>
  group_by(group) |> mutate(p_within_group = wt / sum(wt)) |> ungroup() |>
  left_join(p_group |> dplyr::select(group, proportion), by = "group") |>
  mutate(P = proportion * p_within_group) |> arrange(group, gender, age_group)
stopifnot(abs(sum(p_cell$P) - 1) < 1e-9)
print(as.data.frame(p_group))

# ---- 4. cases, deaths, YLD, YLL ---------------------------------------------
cases <- agg |> filter(Year %in% YEARS) |>
  tidyr::crossing(p_cell |> dplyr::select(group, gender, age_group, P)) |>
  mutate(cases = khis_total * P) |>
  dplyr::select(county, ck, Year, group, gender, age_group, cases)

deaths <- trk |> filter(mode == "Mortality") |>
  group_by(ck, Year, group, gender, age_group) |> summarise(deaths = sum(mult), .groups = "drop")

bod <- cases |>
  left_join(deaths, by = c("ck", "Year", "group", "gender", "age_group")) |>
  mutate(deaths = replace_na(deaths, 0)) |>
  left_join(pop |> dplyr::select(ck, Year, gender, age_group, population, life_expectancy),
            by = c("ck", "Year", "gender", "age_group")) |>
  left_join(DW, by = "group") |>
  mutate(yld = cases * dw * duration, yld_lo = cases * dw_lo * duration, yld_hi = cases * dw_hi * duration,
         yll = deaths * life_expectancy, daly = yld + yll, age_band = age_band(age_group))
stopifnot("population missing for some cells" = !anyNA(bod$population))

# annual means over YEARS for levels that do not include Year
annual <- function(d, by) {
  d |> group_by(across(all_of(by))) |> summarise(across(c(cases, deaths, yld, yld_lo, yld_hi, yll, daly), sum), .groups = "drop") |>
    mutate(across(c(cases, deaths, yld, yld_lo, yld_hi, yll, daly), ~ .x / length(YEARS)))
}
make_level <- function(by, label) {
  d <- annual(bod |> group_by(across(all_of(c(by, "Year")))) |> summarise(across(c(cases, deaths, yld, yld_lo, yld_hi, yll, daly), sum), .groups = "drop"), by)
  pb <- intersect(by, c("county", "gender", "age_group", "age_band"))
  p  <- pop |> mutate(age_band = age_band(age_group)) |>
    group_by(across(all_of(c(pb, "Year")))) |> summarise(pop = sum(population), .groups = "drop") |>
    group_by(across(all_of(pb))) |> summarise(pop = mean(pop), .groups = "drop")
  if (length(pb)) d <- left_join(d, p, by = pb) else d$pop <- mean(pop |> group_by(Year) |> summarise(p = sum(population)) |> pull(p))
  d |> mutate(level = label, prev_rate = cases / pop * 1e5, mort_rate = deaths / pop * 1e5, daly_rate = daly / pop * 1e5,
              across(c(cases, deaths, yld, yld_lo, yld_hi, yll, daly), ~ round(.x, 1)),
              across(c(prev_rate, mort_rate, daly_rate), ~ round(.x, 2))) |>
    dplyr::select(level, everything())
}
make_year <- function(by) {
  d <- bod |> group_by(across(all_of(c(by, "Year")))) |>
    summarise(across(c(cases, deaths, yld, yld_lo, yld_hi, yll, daly), sum), .groups = "drop")
  pb <- intersect(by, c("county", "gender", "age_group", "age_band"))
  p <- pop |> mutate(age_band = age_band(age_group)) |> group_by(across(all_of(c(pb, "Year")))) |>
    summarise(pop = sum(population), .groups = "drop")
  d |> left_join(p, by = c(pb, "Year")) |>
    mutate(prev_rate = cases / pop * 1e5, mort_rate = deaths / pop * 1e5, daly_rate = daly / pop * 1e5,
           across(c(cases, deaths, yld, yld_lo, yld_hi, yll, daly), ~ round(.x, 1)),
           across(c(prev_rate, mort_rate, daly_rate), ~ round(.x, 2)))
}

# national rates use all-age population, so group-level rows need the national population too
nat_pop <- pop |> group_by(Year) |> summarise(pop = sum(population)) |> pull(pop) |> mean()

out <- list(
  National_by_year   = make_year(character(0)) |> mutate(group = "All arthropathies / joint pain") |> dplyr::select(group, everything()),
  Group_by_year      = make_year("group"),
  Group_annual_mean  = make_level("group", "group") |> mutate(pop = nat_pop) |>
                         mutate(prev_rate = round(cases / pop * 1e5, 2), mort_rate = round(deaths / pop * 1e5, 2), daly_rate = round(daly / pop * 1e5, 2)),
  Sex                = make_level(c("gender", "group"), "sex x group"),
  Age_group          = make_level(c("age_group", "group"), "age group x group"),
  Age_band           = make_level(c("age_band", "group"), "age band x group"),
  County             = make_level(c("county", "group"), "county x group"),
  County_year        = make_year(c("county", "group")),
  Sex_age_county_year = bod |> group_by(county, Year, group, gender, age_band) |>
                         summarise(across(c(cases, deaths, yld, yll, daly), sum), .groups = "drop") |>
                         mutate(across(c(cases, deaths, yld, yll, daly), ~ round(.x, 1)))
)
# totals across the three groups, per level, for the headline tables
tot <- function(d, by) d |> group_by(across(all_of(by))) |>
  summarise(across(any_of(c("cases", "deaths", "yld", "yll", "daly")), sum), .groups = "drop")
out$Total_by_year <- tot(out$Group_by_year, "Year") |>
  left_join(pop |> group_by(Year) |> summarise(pop = sum(population)), by = "Year") |>
  mutate(prev_rate = round(cases / pop * 1e5, 1), across(c(cases, deaths, yld, yll, daly), ~ round(.x)))
out$KHIS_all_years <- agg |> dplyr::select(county, Year, khis_total) |>
  pivot_wider(names_from = Year, values_from = khis_total)

notes <- tibble(
  item = c("Data", "Case estimate", "Groups", "Sex / age", "Tracker weighting", "Deaths", "YLD", "YLL", "Rates",
           "Years", "Intervals", "Caveats"),
  text = c(
    "KHIS aggregate 'Arthritis, joint pains etc.' by county and year (Arthrities_jointpain.xls); tracker = M&MCCoD records with ICD-11 Level 3 Arthropathies (Cache/dfs_df_clean.rds).",
    "cases(county, year, group, sex, age) = KHIS total(county, year) x P(group, sex, age); the aggregate is taken as the case count, so no facility weighting is applied to it.",
    "Hip osteoarthritis = Level 5 'Osteoarthritis of hip' (FA00.x); Knee osteoarthritis = 'Osteoarthritis of knee' (FA01.x); Other = every other Level 5 group within Arthropathies (includes unspecified osteoarthritis, inflammatory, infection-related and other joint disorders).",
    "P(sex, age | group) from tracker morbidity records, national, pooled 2022-2025; records with sex other than female/male or missing age are dropped.",
    "Tracker records weighted by 1 / county Level 4-6 facility weight (method M1b); records with no county are dropped.",
    "M1b-weighted tracker deaths by county, year, group, sex and age; not derived from the KHIS aggregate (which has no deaths).",
    "cases x disability weight x 1 year. GBD 2023 'Musculoskeletal problems, lower limbs, moderate' (0.08, 0.05-0.11) is applied to all three groups; edit DW at the top of the script to change it. yld_lo / yld_hi use the DW bounds.",
    "deaths x remaining life expectancy for the county, year, age group and sex (CEMA warehouse life table).",
    "Per 100,000 of the county / sex / age population (CEMA warehouse). Group-level national rates use the total national population.",
    "2022-2025: years with tracker, population and life-table data. KHIS totals for 2017-2021 and the partial 2026 are in sheet KHIS_all_years.",
    "No sampling intervals: KHIS totals are counts, and proportions come from a single tracker sample. YLD range reflects the disability-weight bounds only.",
    "KHIS category is broader than the Arthropathies level (it includes joint pain), so applying tracker proportions assumes the same composition; tracker is inpatient so age/sex shares may differ from outpatient; proportions are national, not county-specific."))

wb <- createWorkbook()
add <- function(nm, d) { addWorksheet(wb, nm); writeData(wb, nm, as.data.frame(d)); setColWidths(wb, nm, cols = 1:ncol(d), widths = "auto"); freezePane(wb, nm, firstRow = TRUE) }
add("Notes", notes); add("Tracker_audit", audit)
add("Proportions_group", p_group |> mutate(across(starts_with("proportion"), ~ round(.x, 5)), weighted = round(weighted, 1)))
add("Proportions_sex_age", p_cell |> mutate(across(c(p_within_group, P, proportion), ~ round(.x, 6)), wt = round(wt, 1)))
for (nm in names(out)) add(substr(nm, 1, 31), out[[nm]])
dir.create(dirname(OUT_FILE), showWarnings = FALSE, recursive = TRUE)
saveWorkbook(wb, OUT_FILE, overwrite = TRUE)
cat("\nWritten:", OUT_FILE, "\n")
print(as.data.frame(out$Total_by_year))
print(as.data.frame(out$Group_annual_mean))
