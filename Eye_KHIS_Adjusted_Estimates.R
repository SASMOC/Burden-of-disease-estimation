# Re-anchor eye-condition estimates on KHIS MoH 735 aggregate data (national, fiscal years) instead of the M&M tracker.
# Old (MoH_735) and 2023-form (MoH_735_2023) indicators are summed per fiscal year: the old form stops being reported
# (reporting rate 100% -> 80.6% -> 7.8% -> 0%) while the new form takes over.
library(readxl); library(readr); library(dplyr); library(tidyr); library(openxlsx)

in_dir <- "Outputs/Specialized_Surgeries_Filled_20261015"
k <- read_excel("~/Downloads/data_eye_clinic.xls", .name_repair = "minimal")
names(k) <- make.unique(trimws(names(k)))
k <- k[grepl("^July 20(22|23|24|25)", k$periodname), ]
fy <- c("FY2022/23", "FY2023/24", "FY2024/25", "FY2025/26")
num <- function(nm) suppressWarnings(as.numeric(k[[nm]]))
s2 <- function(a, b) rowSums(cbind(num(a), num(b)), na.rm = TRUE)

khis <- tibble(
  fy = fy,
  cataract_cases    = s2("MoH_735  Cataract", "MoH_735_2023  Cataract"),
  glaucoma_cases    = s2("MoH_735 Glaucoma", "MoH_735_2023 Glaucoma"),
  dr_cases          = s2("MoH_735 Diabetes with Retinopathy", "MoH_735_2023 Diabetes with Retinopathy"),
  cataract_surgery  = rowSums(cbind(num("MoH_735 Cataract operation with IOL implantation"), num("MoH_735_2023 Cataract operation with IOL implantation"),
                                    num("MoH_735 Cataract operation without IOL implantation"), num("MoH_735_2023 Cataract operation without IOL implantation")), na.rm = TRUE),
  glaucoma_surgery  = s2("MoH_735 Glaucoma Surgery", "MoH_735_2023 Glaucoma Surgery"),
  vitrectomy_all    = s2("MoH_735 Vitrectomy", "MoH_735_2023 Vitrectomy"),
  reporting_rate_old_form = num("MoH 735 Ophthalmic Services Unit  - Reporting rate")
)

map <- tribble(~entered, ~khis_col, ~khis_label, ~surg_col,
  "9B10.0", "cataract_cases", "KHIS cataract cases (old + 2023 form)",           "cataract_surgery",
  "9C61",   "glaucoma_cases", "KHIS glaucoma cases (old + 2023 form)",           "glaucoma_surgery",
  "9B71.0", "dr_cases",       "KHIS diabetes with retinopathy (old + 2023 form)", "vitrectomy_all")

d <- read_csv(file.path(in_dir, "package_condition_estimates_long.csv"), show_col_types = FALSE)
eye <- d %>% filter(rowtype == "Condition", specialty == "Ophthalmic" | grepl("itrect", intervention)) %>%
  mutate(sb = coalesce(sb, 1), sl = coalesce(sl, 1), sh = coalesce(sh, 1)) %>% distinct(intervention, entered, .keep_all = TRUE)

yrs <- khis %>% filter(fy %in% fy[1:3])      # matches tracker window 2022-2025
res <- eye %>% left_join(map, by = "entered") %>% rowwise() %>% mutate(
  khis_mean = if (!is.na(khis_col)) mean(yrs[[khis_col]]) else NA_real_,
  khis_min  = if (!is.na(khis_col)) min(yrs[[khis_col]]) else NA_real_,
  khis_max  = if (!is.na(khis_col)) max(yrs[[khis_col]]) else NA_real_,
  surgeries_done_latest_fy = if (!is.na(surg_col)) khis[[surg_col]][3] else NA_real_
) %>% ungroup() %>% mutate(
  adj_factor = khis_mean / tri,                      # KHIS-to-tracker scaling (tracker coverage = 1/factor)
  tracker_coverage = tri / khis_mean,
  target_tracker = tri * pb * sb,
  target_khis = khis_mean * pb * sb,
  target_khis_lo = khis_min * pl * sl, target_khis_hi = khis_max * ph * sh,
  status = ifelse(is.na(khis_col), "No KHIS indicator: tracker value retained (likely under-captured)", "KHIS-anchored")
)
out <- res %>% transmute(intervention, icd11 = entered, disease, status, tracker_obs_4yr = obs4, tracker_M5_MOH718_per_yr = a_m5, tracker_triangulated_per_yr = tri,
  khis_indicator = khis_label, khis_mean_FY22_25 = khis_mean, khis_min = khis_min, khis_max = khis_max,
  khis_FY2025_26 = vapply(khis_col, function(cn) if (is.na(cn)) NA_real_ else khis[[cn]][4], numeric(1)),
  tracker_coverage_of_khis = tracker_coverage, M5_coverage_of_khis = a_m5 / khis_mean, khis_to_tracker_factor = adj_factor,
  pct_needing_surgery = pb, procedure_share = sb, target_tracker_based = target_tracker,
  target_khis_based = target_khis, target_khis_lo, target_khis_hi,
  khis_procedures_done_FY2024_25 = surgeries_done_latest_fy, sha3_patients_9mo = claims_sha3)
out <- out %>% mutate(across(where(is.numeric), ~round(., 3)))
wb <- createWorkbook()
addWorksheet(wb, "KHIS-adjusted eye targets"); writeData(wb, 1, out)
addWorksheet(wb, "KHIS annual series"); writeData(wb, 2, khis)
addWorksheet(wb, "Notes"); writeData(wb, 3, tibble(note = c(
  "KHIS = national MoH 735 (ophthalmic services) from data_eye_clinic.xls. Old-form and 2023-form indicators are summed per fiscal year.",
  "KHIS mean uses FY2022/23-FY2024/25 to match the tracker window (2022-2025). FY2025/26 shown for reference.",
  "Target (KHIS-based) = KHIS annual cases x % needing surgery x procedure share. Range = KHIS min/max across years x low/high % needing surgery.",
  "KHIS counts are national facility-reported diagnoses (not unique persons) and old-form reporting collapsed after 2023/24; treat as a lower bound.",
  "Validation: cataract KHIS-based target vs cataract operations done; glaucoma KHIS-based target vs glaucoma surgeries done.",
  "Conditions with no KHIS indicator keep the tracker value; no scaling factor was transferred from other conditions because factors differ widely.")))
setColWidths(wb, 1, 1:ncol(out), 18); setColWidths(wb, 3, 1, 140)
saveWorkbook(wb, file.path(in_dir, "Eye_Targets_KHIS_Adjusted.xlsx"), overwrite = TRUE)
print(as.data.frame(out %>% select(icd11, disease, tracker_M5_MOH718_per_yr, tracker_triangulated_per_yr, khis_mean_FY22_25, tracker_coverage_of_khis, target_tracker_based, target_khis_based, khis_procedures_done_FY2024_25)), digits = 3)
print(as.data.frame(khis))
