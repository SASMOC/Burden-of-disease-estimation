# =============================================================================
# SURGICAL CONDITIONS - FACILITY ATTENDANCE PROFILE (KHIS M&M TRACKER)
# =============================================================================
# Companion to Surgical_Interventions_Target_Population_6Methods.R.
# Shows how people with the conditions behind each SHA surgical intervention
# have been presenting to health facilities, 2022-2025:
#   trend (year, month), KEPH level, facility ownership, county, sex, age,
#   length of stay and in-facility deaths.
# Records are matched with the same rule as the estimates: Final_Code starts
# with any ICD-11 code listed for the intervention in 'unique_interventions'.
# 'Admissions' = Morbidity-mode records; 'Deaths' = Mortality-mode records.
# Outputs: Outputs/Surgical_Conditions_Facility_Attendance_<date>.xlsx (+ PNGs)
#          Outputs/Surgical_Conditions_Attendance_Summary_<date>.csv
# =============================================================================

rm(list = ls()); gc()
suppressMessages({ library(tidyverse); library(readxl); library(openxlsx); library(scales) })
options(scipen = 999, dplyr.summarise.inform = FALSE)

YEARS   <- 2022:2025
OUT_DIR <- "Outputs"
STAMP   <- format(Sys.Date(), "%Y%m%d")
SUBSET  <- "Cache/surgical_conditions_subset.rds"
PNG_DIR <- file.path(OUT_DIR, paste0("Surgical_Attendance_Charts_", STAMP))
OUT_XL  <- file.path(OUT_DIR, paste0("Surgical_Conditions_Facility_Attendance_", STAMP, ".xlsx"))
OUT_CSV <- file.path(OUT_DIR, paste0("Surgical_Conditions_Attendance_Summary_", STAMP, ".csv"))
dir.create(PNG_DIR, showWarnings = FALSE, recursive = TRUE)

pct <- function(n, d) ifelse(d > 0, n / d * 100, NA_real_)
KEPH_ORDER <- c("Level 2", "Level 3", "Level 4", "Level 5", "Level 6", "Unknown")
PAL <- c(Admissions = "#2a78b5", Deaths = "#c8553d")
theme_bod <- theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank(),
        legend.position = "top")

# -----------------------------------------------------------------------------
# 1. Mapping (same as the estimation script)
# -----------------------------------------------------------------------------
map <- read_excel("exploded_surgeries_per_patient.xlsx", sheet = "unique_interventions",
                  range = cell_cols("A:F")) |>
  mutate(no = row_number()) |>
  rename(intervention = Intervention_name, icd = `ICD-11`)
spec <- read_excel("exploded_surgeries_per_patient.xlsx", sheet = "All Surgeries Ranked") |>
  dplyr::select(intervention = intervention_name, specialty)
code_list <- map |>
  filter(!is.na(icd), icd != "N/A") |>
  separate_rows(icd, sep = ";") |>
  mutate(icd = str_to_lower(str_trim(icd))) |>
  filter(icd != "") |>
  distinct(no, intervention, icd) |>
  left_join(spec, by = "intervention")

# -----------------------------------------------------------------------------
# 2. Record-level subset of the tracker (cached after first build)
# -----------------------------------------------------------------------------
if (file.exists(SUBSET)) {
  sub <- readRDS(SUBSET)
} else {
  source("master_cleaning.R")
  fac <- facilities_df |>
    mutate(keph_level_name = case_when(code == 13939 ~ "Level 6", TRUE ~ keph_level_name),
           code = as.character(code)) |>
    dplyr::select(code, county, keph_level_name, owner_type_name, facility = official_name)
  base <- dfs_df |> filter(Year %in% YEARS, !is.na(Final_Code))
  rm(dfs_df); gc()
  uniq <- unique(base$Final_Code)
  hits <- unique(unlist(lapply(unique(code_list$icd), function(cd) uniq[startsWith(uniq, cd)])))
  sub <- base |>
    filter(Final_Code %in% hits) |>
    mutate(`Organisation unit code` = as.character(`Organisation unit code`),
           mode = if_else(`M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown"),
                          "Deaths", "Admissions")) |>
    left_join(fac, by = c("Organisation unit code" = "code")) |>
    transmute(Final_Code, Year, DateTime, mode, gender,
              age_group = fix_age_groups(`Age years categorical`),
              county = fix_county_names(county), keph_level_name, owner_type_name, facility,
              # same derivation as master_cleaning.R (not stored in the cache)
              los_days = if_else(is.na(duration_a),
                                 coalesce(duration_b, duration_c, duration_stay_in_hospital),
                                 duration_a))
  rm(base); gc()
  saveRDS(sub, SUBSET)
}
sub <- sub |>
  mutate(month = floor_date(as.Date(DateTime), "month"),
         gender = str_to_title(gender),
         keph_level_name = factor(replace_na(keph_level_name, "Unknown"), levels = KEPH_ORDER),
         owner = case_when(
           owner_type_name == "Ministry of Health" ~ "Public (MOH)",
           str_detect(owner_type_name, regex("faith|mission|church|catholic|christian|islam|muslim|fbo", TRUE)) ~ "Faith-based",
           str_detect(owner_type_name, regex("private|company", TRUE)) ~ "Private",
           is.na(owner_type_name) ~ "Unknown",
           TRUE ~ "Other public / NGO"),
         child = age_group %in% c("0 - 1", "1-4", "5-9", "10-14"))
cat("[2] Matched tracker records 2022-2025:", nrow(sub), "\n")
print(count(sub, owner_type_name, owner) |> arrange(desc(n)))

# Final_Code -> intervention links (each record has one Final_Code, so no double counting)
uniq <- unique(sub$Final_Code)
link <- code_list |>
  mutate(Final_Code = map(icd, ~ uniq[startsWith(uniq, .x)])) |>
  unnest(Final_Code) |>
  distinct(no, intervention, specialty, Final_Code)

# -----------------------------------------------------------------------------
# 3. Per-intervention attendance summary
# -----------------------------------------------------------------------------
adm <- sub |> filter(mode == "Admissions")
fc <- sub |>
  group_by(Final_Code) |>
  summarise(
    adm = sum(mode == "Admissions"), deaths = sum(mode == "Deaths"),
    adm_2023 = sum(mode == "Admissions" & Year == 2023),
    adm_2025 = sum(mode == "Admissions" & Year == 2025),
    l46  = sum(mode == "Admissions" & keph_level_name %in% c("Level 4", "Level 5", "Level 6")),
    l23  = sum(mode == "Admissions" & keph_level_name %in% c("Level 2", "Level 3")),
    pub  = sum(mode == "Admissions" & owner == "Public (MOH)"),
    priv = sum(mode == "Admissions" & owner %in% c("Private", "Faith-based")),
    fem  = sum(mode == "Admissions" & gender %in% "Female"),
    sexk = sum(mode == "Admissions" & gender %in% c("Female", "Male")),
    kid  = sum(mode == "Admissions" & child),
    .groups = "drop")

top_cty <- adm |> count(Final_Code, county) |>
  inner_join(link, by = "Final_Code", relationship = "many-to-many") |>
  group_by(no, county) |> summarise(n = sum(n), .groups = "drop") |>
  group_by(no) |> mutate(p = n / sum(n)) |>
  slice_max(n, n = 3, with_ties = FALSE) |>
  summarise(`Top 3 counties (share of admissions)` =
              paste0(replace_na(county, "Unknown"), " (", percent(p, 1), ")", collapse = "; "))

att <- link |> inner_join(fc, by = "Final_Code") |>
  group_by(no) |> summarise(across(adm:kid, sum)) |>
  transmute(no,
    `Tracker admissions 2022-2025` = adm,
    `Tracker deaths 2022-2025` = deaths,
    `Admissions change 2023 to 2025 (%)` = round(pct(adm_2025 - adm_2023, adm_2023), 1),
    `% admitted at Level 4-6` = round(pct(l46, adm), 1),
    `% admitted at Level 2-3` = round(pct(l23, adm), 1),
    `% in public (MOH) facilities` = round(pct(pub, adm), 1),
    `% in private/faith-based facilities` = round(pct(priv, adm), 1),
    `% female` = round(pct(fem, sexk), 1),
    `% children <15 y` = round(pct(kid, adm), 1),
    `In-facility case fatality (%)` = round(pct(deaths, adm + deaths), 2)) |>
  left_join(top_cty, by = "no")

# Median length of stay per intervention (admissions, 0-365 days; raw values have outliers)
los_by_fc <- split(adm$los_days, adm$Final_Code)
los_med <- link |> group_by(no) |>
  summarise(`Median length of stay (days)` = {
    v <- unlist(los_by_fc[Final_Code], use.names = FALSE)
    v <- v[!is.na(v) & v >= 0 & v <= 365]
    if (length(v)) median(v) else NA_real_ })
att <- att |> left_join(los_med, by = "no") |>
  relocate(`Median length of stay (days)`, .before = `In-facility case fatality (%)`)
att <- map |> dplyr::select(no, intervention) |> left_join(spec, by = "intervention") |>
  left_join(att, by = "no")
write_csv(att, OUT_CSV)

# Per-intervention long tables (year x mode, KEPH level, ownership, age-sex)
long_by <- function(...) {
  sub |> count(Final_Code, mode, ...) |>
    inner_join(link, by = "Final_Code", relationship = "many-to-many") |>
    group_by(no, intervention, mode, ...) |> summarise(n = sum(n), .groups = "drop")
}
t_year  <- long_by(Year) |> pivot_wider(names_from = Year, values_from = n, values_fill = 0)
t_keph  <- long_by(keph_level_name) |> filter(mode == "Admissions") |>
  pivot_wider(names_from = keph_level_name, values_from = n, values_fill = 0)
t_owner <- long_by(owner) |> filter(mode == "Admissions") |>
  pivot_wider(names_from = owner, values_from = n, values_fill = 0)
t_age   <- long_by(age_group, gender) |> filter(mode == "Admissions")

# -----------------------------------------------------------------------------
# 4. Overall picture (all matched records, each record counted once) + charts
# -----------------------------------------------------------------------------
ov_month <- sub |> filter(!is.na(month), year(month) %in% YEARS) |> count(month, mode)
ov_keph  <- adm |> count(Year, keph_level_name) |> group_by(Year) |> mutate(share = n / sum(n))
ov_owner <- adm |> count(Year, owner) |> group_by(Year) |> mutate(share = n / sum(n))
ov_cty   <- adm |> count(county, sort = TRUE) |> mutate(county = replace_na(county, "Unknown"))
ov_age   <- adm |> filter(gender %in% c("Female", "Male"), !is.na(age_group)) |> count(age_group, gender)
ov_spec  <- sub |> inner_join(distinct(link, specialty, Final_Code), by = "Final_Code",
                              relationship = "many-to-many") |>
  filter(mode == "Admissions") |> count(specialty, Year)

charts <- list()
charts$trend <- ggplot(ov_month, aes(month, n, colour = mode)) + geom_line(linewidth = 0.9) +
  scale_colour_manual(values = PAL, name = NULL) + scale_y_continuous(labels = comma) +
  labs(title = "Monthly facility attendance for surgical conditions, 2022-2025",
       subtitle = "KHIS M&M tracker records matched to the ICD-11 codes of the 534 SHA surgical interventions",
       x = NULL, y = "Records per month") + theme_bod
charts$keph <- ggplot(ov_keph, aes(factor(Year), share, fill = keph_level_name)) +
  geom_col(width = 0.7) + scale_y_continuous(labels = percent) +
  scale_fill_manual(values = c("#cfe1f2", "#93c3df", "#4b97c9", "#1764ab", "#08306b", "#bdbdbd"), name = "KEPH level") +
  labs(title = "Where admissions happen: KEPH level of facility", x = NULL, y = "Share of admissions") + theme_bod
charts$owner <- ggplot(ov_owner, aes(factor(Year), share, fill = owner)) +
  geom_col(width = 0.7) + scale_y_continuous(labels = percent) +
  scale_fill_manual(values = c("Public (MOH)" = "#2a78b5", "Faith-based" = "#e3a33b", "Private" = "#7f63b8",
                               "Other public / NGO" = "#6aa84f", "Unknown" = "#bdbdbd"), name = NULL) +
  labs(title = "Facility ownership of admissions", x = NULL, y = "Share of admissions") + theme_bod
charts$county <- ggplot(ov_cty, aes(n, reorder(county, n))) + geom_col(fill = "#2a78b5", width = 0.75) +
  scale_x_continuous(labels = comma) +
  labs(title = "Admissions by county, 2022-2025", x = "Admissions", y = NULL) +
  theme_bod + theme(axis.text.y = element_text(size = 7))
age_levels <- c("0 - 1", "1-4", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44",
                "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80+")
charts$pyramid <- ov_age |> filter(age_group %in% age_levels) |>
  mutate(age_group = factor(age_group, levels = age_levels), n = if_else(gender == "Male", -n, n)) |>
  ggplot(aes(n, age_group, fill = gender)) + geom_col(width = 0.85) +
  scale_x_continuous(labels = function(x) comma(abs(x))) +
  scale_fill_manual(values = c(Female = "#c8553d", Male = "#2a78b5"), name = NULL) +
  labs(title = "Age and sex of people admitted, 2022-2025", x = "Admissions", y = "Age group") + theme_bod
charts$specialty <- ggplot(ov_spec |> filter(!is.na(specialty)),
                           aes(n, reorder(specialty, n, sum), fill = factor(Year))) +
  geom_col(position = "dodge", width = 0.8) +
  scale_x_continuous(labels = comma, expand = expansion(mult = c(0, 0.08))) +
  scale_fill_brewer(palette = "Blues", name = NULL) +
  labs(title = "Admissions for conditions treated by each surgical specialty",
       subtitle = "A record counts once per specialty; conditions shared across specialties appear in each",
       x = "Admissions", y = NULL) + theme_bod
dims <- list(trend = c(10, 5), keph = c(8, 5), owner = c(8, 5), county = c(8, 10), pyramid = c(8, 6), specialty = c(10, 6))
for (nm in names(charts))
  ggsave(file.path(PNG_DIR, paste0(nm, ".png")), charts[[nm]], width = dims[[nm]][1], height = dims[[nm]][2], dpi = 150, bg = "white")

# -----------------------------------------------------------------------------
# 5. Excel workbook
# -----------------------------------------------------------------------------
wb <- createWorkbook()
hs <- createStyle(textDecoration = "bold", fgFill = "#1F4E78", fontColour = "#FFFFFF", wrapText = TRUE, valign = "center")
add_tab <- function(name, df, widths = 14) {
  addWorksheet(wb, name)
  writeDataTable(wb, name, df, tableStyle = "TableStyleMedium2", headerStyle = hs)
  setColWidths(wb, name, cols = seq_along(df), widths = widths)
  freezePane(wb, name, firstRow = TRUE, firstCol = TRUE)
}
addWorksheet(wb, "Charts")
r <- 1
for (nm in names(charts)) {
  insertImage(wb, "Charts", file.path(PNG_DIR, paste0(nm, ".png")), startRow = r, startCol = 1,
              width = dims[[nm]][1], height = dims[[nm]][2], units = "in")
  r <- r + ceiling(dims[[nm]][2] * 5) + 2
}
add_tab("Attendance by intervention", att, c(6, 50, 20, rep(14, 11), 50))
add_tab("By year", t_year)
add_tab("By KEPH level", t_keph)
add_tab("By ownership", t_owner)
add_tab("By age and sex", t_age)
add_tab("Overall monthly", ov_month)
add_tab("Overall by county", ov_cty)
addWorksheet(wb, "Methodology")
writeData(wb, "Methodology", tibble(
  Topic = c("Source", "Matching", "Admissions / deaths", "Period", "KEPH level / ownership",
            "Length of stay", "Case fatality", "Shared conditions", "Caveat"),
  Explanation = c(
    "KHIS Morbidity & Mortality (M&M) tracker, cleaned dataset (Cache/dfs_df_clean.rds via master_cleaning.R).",
    "A record belongs to an intervention when its Final_Code starts with any ICD-11 code in that intervention's ICD-11 column (unique_interventions sheet). Each record has one Final_Code, so it is counted once per intervention.",
    "Admissions = Morbidity-mode records (discharged alive); Deaths = Mortality/Bid/Unknown-mode records.",
    "2022-2025. 2022 is a partial year of tracker roll-out (records start mid-2022), so the trend column compares 2023 with 2025. Near-zero months (e.g. Mar 2024, Mar 2025) reflect reporting gaps, not true drops.",
    "From the facility master list (Geocodes_AllHealthFacilitiesInKenya.xlsx) joined on organisation unit code; 'Unknown' where the facility code did not match.",
    "Median of the tracker length-of-stay field (duration_a, else duration_b/c/stay in hospital, as in master_cleaning.R), admissions only, 0-365 days; raw values contain implausible outliers (negative and >30,000 days).",
    "Deaths / (admissions + deaths) among tracker records - an in-facility measure, not population mortality.",
    "Interventions that share conditions (e.g. SICS and phaco cataract surgery) show the same attendance profile; overall charts count each record once.",
    "The tracker captures inpatient attendance at reporting facilities; it shows how people with these conditions use facilities, not whether the specific surgery was done.")),
  headerStyle = hs)
setColWidths(wb, "Methodology", 1:2, c(24, 130))
saveWorkbook(wb, OUT_XL, overwrite = TRUE)
cat("[5] Saved:", OUT_XL, "\n[5] Saved:", OUT_CSV, "\n[5] Charts:", PNG_DIR, "\n")
