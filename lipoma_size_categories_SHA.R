# =============================================================================
# LIPOMA EXCISION - SIZE CATEGORIES BASED ON SHA UTILIZATION
# =============================================================================
# Categories (as in the three procedure scripts):
#   A. Lipoma smaller than 3.5 x 3.5 cm  -> NO SHA package exists (done as a minor / outpatient procedure,
#                                           not reimbursed as a surgical package) - SHA utilization = 0
#   B. Lipoma above 3.5 x 3.5 cm (up to 8.5 cm)
#                                        -> SHA-19-134  "Excision of lipoma (Over 3.5 x 3.5 cm)"
#   C. Lipoma above 8.5 cm               -> SHA-19-133  "Excision of lipoma / lump (> 8cm)"
#                                           (SHA words the cut-off as 8 cm; treated as the 8.5 cm category)
# The two SHA packages are separate tariff lines with their own claims and are treated as mutually
# exclusive, so B and C are never double counted.
#
# What this script does
#   1. Pulls SHA utilization (12 months Jul 2025 - Jun 2026), the 22-month claims history (cost, facilities)
#      and the SHA-19 county / year / sex / age detail for the two packages.
#   2. Categorises lipoma excision into A, B, C and gives each category's SHA share.
#   3. Compares SHA utilization with the tracker-based population in need and target population from the three
#      procedure workbooks (INTERV-LIPOMA-Excision-*.R) to show how much of each category the M&M tracker captures.
#   4. Gives an SHA-anchored category estimate: B and C = SHA utilization (a LOWER BOUND - insured, claimed care only);
#      A = derived from the literature indication ratio against B (clearly flagged as derived, not observed).
# =============================================================================

suppressMessages({
  library(tidyverse); library(readxl); library(openxlsx); library(scales)
})
options(scipen = 999, dplyr.summarise.inform = FALSE, width = 150)

colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")
STAMP <- format(Sys.Date(), "%Y%m%d")
OUT   <- file.path("Outputs", paste0("lipoma size categories SHA utilization_", STAMP, ".xlsx"))
PLOT  <- file.path("Outputs", "Plots", "Lipoma_size_categories"); dir.create(PLOT, recursive = TRUE, showWarnings = FALSE)

UTIL_FILE   <- "claims data /Aggregated_utilization_data_Jul2025-Jun2026-services.xlsx"
ALL_FILE    <- "claims data /Interventions all.xlsx"
SHA19_FILE  <- "claims data /SHA-19_Surgical_by_Intervention_County_Year_Gender_Age_data.xlsx"

CATS <- tibble(
  Category   = c("A. Smaller than 3.5 x 3.5 cm", "B. Above 3.5 x 3.5 cm (up to 8.5 cm)", "C. Above 8.5 cm"),
  Key        = c("A", "B", "C"),
  SHA_code   = c(NA, "SHA-19-134", "SHA-19-133"),
  SHA_name   = c("No SHA package", "Excision of lipoma (Over 3.5 x 3.5 cm)", "Excision of lipoma / lump (> 8cm)"),
  Workbook   = c("lipoma excision up to 3.5 cm", "lipoma excision 3.5 to 8.5 cm", "lipoma excision over 8.5 cm"),
  # indication-weighted size share used in the procedure scripts: size share x share with an indication for excision
  # (Nigeria, Ezike 2024 size distribution; indication shares are the scripts' ASSUMPTIONS 0.20 / 0.85 / 0.95)
  Lit_size_share  = c(.204, .485, .311),
  Lit_indication  = c(.20, .85, .95)
)

# -----------------------------------------------------------------------------
# 1. SHA UTILIZATION (12 months) AND CLAIMS HISTORY (22 months)
# -----------------------------------------------------------------------------
cat("[1] SHA utilization...\n")
u <- read_excel(UTIL_FILE); names(u) <- c("icd", "intervention", "patients", "encounters")
sha12 <- CATS |> filter(!is.na(SHA_code)) |>
  mutate(hit = map(SHA_name, ~ u |> filter(intervention == .x))) |>
  mutate(patients_12m = map_dbl(hit, ~ sum(.x$patients)), encounters_12m = map_dbl(hit, ~ sum(.x$encounters)),
         icd11 = map_chr(hit, ~ paste(unique(.x$icd), collapse = ", "))) |>
  dplyr::select(Key, patients_12m, encounters_12m, icd11)
stopifnot(all(sha12$patients_12m > 0))

a <- read_excel(ALL_FILE)
sha22 <- a |> filter(`Intervention code` %in% CATS$SHA_code) |>
  transmute(SHA_code = `Intervention code`, `First month`, `Last month`, `Months with activity`, Claims,
            `Unique facilities`, `Unique patients 22m` = `Unique patients`, `Amount (KES)`,
            `Mean amount per claim (KES)`, `Claims per patient` = `Claims per patient (frequency)`)

# -----------------------------------------------------------------------------
# 2. SHA-19 COUNTY / YEAR / SEX / AGE DETAIL
# -----------------------------------------------------------------------------
cat("[2] SHA-19 county / sex / age detail...\n")
r <- suppressMessages(read_excel(SHA19_FILE, "County-Year-Gender-Age", col_names = FALSE))
hdr <- which(apply(r, 1, function(x) any(str_to_lower(as.character(x)) == "county", na.rm = TRUE)))[1]
d <- r[(hdr + 1):nrow(r), ]; names(d) <- make.unique(as.character(unlist(r[hdr, ])))
age_cols <- names(d)[str_detect(names(d), "years$|^Unknown$")]
d <- d |> filter(`Intervention code` %in% CATS$SHA_code) |>
  mutate(across(c(all_of(age_cols), `Total claims`), ~ suppressWarnings(as.numeric(.x)))) |>
  left_join(CATS |> dplyr::select(Key, SHA_code), by = c("Intervention code" = "SHA_code"))

by_year_sex <- d |> group_by(Key, Year, Gender) |> summarise(Claims = sum(`Total claims`, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = Gender, values_from = Claims, values_fill = 0) |>
  mutate(Total = rowSums(across(where(is.numeric) & !matches("^Year$")))) |> arrange(Key, Year)
by_age <- d |> pivot_longer(all_of(age_cols), names_to = "Age band", values_to = "Claims") |>
  group_by(Key, `Age band`) |> summarise(Claims = sum(Claims, na.rm = TRUE), .groups = "drop") |>
  group_by(Key) |> mutate(`Share of category claims (%)` = round(Claims / sum(Claims) * 100, 1)) |> ungroup() |>
  mutate(`Age band` = factor(`Age band`, levels = age_cols)) |> arrange(Key, `Age band`)
by_county <- d |> group_by(Key, County) |> summarise(Claims = sum(`Total claims`, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = Key, values_from = Claims, values_fill = 0, names_prefix = "Claims ") |>
  mutate(Total = rowSums(across(starts_with("Claims ")))) |> arrange(desc(Total))
cat("   claims rows read:", nrow(d), "| years:", paste(sort(unique(d$Year)), collapse = ", "), "\n")

# -----------------------------------------------------------------------------
# 3. TRACKER-BASED ESTIMATES FROM THE THREE PROCEDURE WORKBOOKS
# -----------------------------------------------------------------------------
cat("[3] Tracker-based estimates from the procedure workbooks...\n")
find_wb <- function(prefix) {
  f <- list.files("Outputs", pattern = paste0("^", prefix, "_2[0-9]+\\.xlsx$"), recursive = TRUE, full.names = TRUE)
  if (!length(f)) return(NA_character_)
  f[which.max(file.mtime(f))]
}
lead_num <- function(x) suppressWarnings(as.numeric(gsub(",", "", sub(" .*", "", x))))
trk <- map_dfr(seq_len(nrow(CATS)), function(i) {
  f <- find_wb(CATS$Workbook[i])
  if (is.na(f)) { warning("Workbook not found for ", CATS$Key[i]); return(NULL) }
  tp <- read.xlsx(f, "Target_Population", check.names = FALSE)
  nd <- read.xlsx(f, "Population_in_Need", check.names = FALSE)
  tibble(Key = CATS$Key[i], Method = tp$Method,
         `Population in need (all lipoma)/yr` = lead_num(nd[[3]]),   # Tier 1: lipoma
         `In need of excision in this size category/yr` = lead_num(tp[[2]]),
         `Target population/yr` = lead_num(tp[[3]]), Source_workbook = basename(f))
})
ADJ <- setdiff(unique(trk$Method), "Unadjusted")
trk_sum <- trk |> filter(Method %in% ADJ) |> group_by(Key) |>
  summarise(trk_need_central = median(`In need of excision in this size category/yr`),
            trk_need_lo = min(`In need of excision in this size category/yr`), trk_need_hi = max(`In need of excision in this size category/yr`),
            trk_target_central = median(`Target population/yr`),
            trk_target_lo = min(`Target population/yr`), trk_target_hi = max(`Target population/yr`),
            trk_unadj = first(`Target population/yr`[Method == "Unadjusted"]), .groups = "drop")

# -----------------------------------------------------------------------------
# 4. CATEGORY TABLE
# -----------------------------------------------------------------------------
cat("[4] Categorising...\n")
sha_total <- sum(sha12$patients_12m)
cat_tab <- CATS |>
  left_join(sha12, by = "Key") |>
  left_join(sha22 |> left_join(CATS |> dplyr::select(Key, SHA_code), by = "SHA_code") |> dplyr::select(-SHA_code), by = "Key") |>
  left_join(trk_sum, by = "Key") |>
  mutate(patients_12m = replace_na(patients_12m, 0), encounters_12m = replace_na(encounters_12m, 0),
         share_sha = patients_12m / sha_total * 100,
         indication_weight = Lit_size_share * Lit_indication)
B_pat <- cat_tab$patients_12m[cat_tab$Key == "B"]
cat_tab <- cat_tab |>
  mutate(
    lit_ratio_to_B = indication_weight / indication_weight[Key == "B"],
    sha_ratio_to_B = patients_12m / B_pat,
    # A has no SHA package: derive its indication-weighted size from the literature ratio against B (flagged DERIVED)
    sha_anchored = ifelse(Key == "A", round(lit_ratio_to_B * B_pat), patients_12m),
    sha_anchor_basis = case_when(
      Key == "A" ~ "DERIVED - no SHA package; literature indication-weighted size ratio (A:B) x SHA patients in B. Not observed; not SHA-funded",
      TRUE ~ "OBSERVED - SHA patients Jul 2025 - Jun 2026 (lower bound: insured, claimed care only)"),
    sha_to_tracker = ifelse(trk_target_central > 0, patients_12m / trk_target_central, NA_real_),
    reconciled_target = pmax(sha_anchored, trk_target_central, na.rm = TRUE))

summary_tab <- cat_tab |>
  transmute(
    `Size category` = Category,
    `SHA package` = SHA_name, `SHA code` = SHA_code, `ICD-11 on SHA claims` = icd11,
    `SHA patients (Jul 2025 - Jun 2026)` = patients_12m, `SHA encounters` = encounters_12m,
    `% of SHA lipoma excision patients` = round(share_sha, 1),
    `SHA unique patients (22 months)` = `Unique patients 22m`, `SHA unique facilities` = `Unique facilities`,
    `Mean KES per claim` = round(`Mean amount per claim (KES)`),
    `Tracker model: in need of excision/yr (median of adjusted methods)` = trk_need_central,
    `Tracker model: target population/yr (median)` = trk_target_central,
    `Tracker model target range (adjusted methods)` = paste(format(round(trk_target_lo), big.mark = ","), "-", format(round(trk_target_hi), big.mark = ",")),
    `SHA patients / tracker target (x)` = round(sha_to_tracker, 1),
    `SHA-anchored category estimate/yr` = sha_anchored,
    `Basis of SHA-anchored estimate` = sha_anchor_basis,
    `Reconciled target (max of SHA-anchored, tracker)` = reconciled_target)
total_row <- tibble(`Size category` = "ALL lipoma excision",
                    `SHA patients (Jul 2025 - Jun 2026)` = sha_total,
                    `SHA encounters` = sum(cat_tab$encounters_12m),
                    `% of SHA lipoma excision patients` = 100,
                    `Tracker model: in need of excision/yr (median of adjusted methods)` = sum(cat_tab$trk_need_central),
                    `Tracker model: target population/yr (median)` = sum(cat_tab$trk_target_central),
                    `SHA patients / tracker target (x)` = round(sha_total / sum(cat_tab$trk_target_central), 1),
                    `SHA-anchored category estimate/yr` = sum(cat_tab$sha_anchored),
                    `Reconciled target (max of SHA-anchored, tracker)` = sum(cat_tab$reconciled_target))
summary_tab <- bind_rows(summary_tab, total_row)

# Consistency check: SHA C:B ratio vs the independent literature-based ratio
check_tab <- tibble(
  Check = c("C : B patients, SHA utilization (observed)", "C : B indication-weighted size ratio, literature (Nigeria size x assumed indication)",
            "A : B indication-weighted size ratio, literature", "SHA patients with no package (category A)"),
  Value = c(round(cat_tab$sha_ratio_to_B[cat_tab$Key == "C"], 2), round(cat_tab$lit_ratio_to_B[cat_tab$Key == "C"], 2),
            round(cat_tab$lit_ratio_to_B[cat_tab$Key == "A"], 2), 0),
  Reading = c("Observed split of paid excisions between the two packages", "Independent expectation from the size distribution",
              "Expected volume of small-lipoma excisions relative to B", "Small lipomas are not reimbursed as a surgical package"))
print(summary_tab |> dplyr::select(1, 5, 7, 12, 14, 15), width = 200)
print(check_tab, width = 200)

# -----------------------------------------------------------------------------
# 5. PLOT (CEMA palette)
# -----------------------------------------------------------------------------
pl <- bind_rows(
  cat_tab |> transmute(Category, Source = "SHA patients (observed, Jul 2025 - Jun 2026)", n = patients_12m),
  cat_tab |> transmute(Category, Source = "Tracker model target (median, adjusted methods)", n = trk_target_central),
  cat_tab |> filter(Key == "A") |> transmute(Category, Source = "Derived from literature ratio (no SHA package)", n = sha_anchored))
p <- ggplot(pl, aes(Category, n, fill = Source)) + geom_col(position = position_dodge(width = .8), width = .75) +
  geom_text(aes(label = comma(round(n))), position = position_dodge(width = .8), vjust = -.4, size = 3.5) +
  scale_fill_manual(values = colors_cema[c(2, 1, 4)]) + scale_y_continuous(labels = comma, expand = expansion(mult = c(0, .12))) +
  labs(title = "Lipoma excision by size category: SHA utilization vs tracker model",
       subtitle = "SHA lists no package for lipomas smaller than 3.5 x 3.5 cm", x = NULL, y = "Patients per year") +
  theme_minimal(base_size = 13) + theme(legend.position = "top", plot.title = element_text(face = "bold"))
ggsave(file.path(PLOT, "Lipoma_size_categories_SHA_vs_tracker.png"), p, width = 12, height = 7, dpi = 300, bg = "white")

# -----------------------------------------------------------------------------
# 6. EXPORT
# -----------------------------------------------------------------------------
wb <- createWorkbook()
hs <- createStyle(fgFill = "#1A3C5E", fontColour = "#FFFFFF", textDecoration = "bold", halign = "center",
                  valign = "center", wrapText = TRUE, fontSize = 11, fontName = "Calibri")
ws <- function(name, df) {
  addWorksheet(wb, name, gridLines = FALSE)
  writeDataTable(wb, name, as.data.frame(df), tableStyle = "TableStyleMedium2", headerStyle = hs, withFilter = TRUE, bandedRows = TRUE)
  setColWidths(wb, name, cols = seq_along(df), widths = "auto"); freezePane(wb, name, firstRow = TRUE)
}
ws("Size_Category_Summary", summary_tab)
ws("Consistency_Check", check_tab)
ws("SHA_Package_Detail", sha22 |> left_join(CATS |> dplyr::select(SHA_code, Key), by = "SHA_code") |> relocate(Key))
ws("SHA_by_Year_Sex", by_year_sex)
ws("SHA_by_Age_Band", by_age)
ws("SHA_by_County", by_county)
ws("Tracker_vs_SHA_by_Method", trk |> left_join(CATS |> dplyr::select(Key, Category), by = "Key") |> relocate(Category) |> dplyr::select(-Key))
ws("Notes", tibble(Note = c(
  "SHA utilization is 12 months of INSURED, CLAIMED care; it is a lower bound on the population needing excision, not an estimate of it.",
  "SHA packages: SHA-19-134 'Excision of lipoma (Over 3.5 x 3.5 cm)' and SHA-19-133 'Excision of lipoma / lump (> 8cm)'. SHA words the upper cut-off as 8 cm; the programme category is 8.5 cm.",
  "The two packages are separate tariff lines with their own claims and are treated as mutually exclusive. If SHA bills larger lipomas under 'Over 3.5 x 3.5 cm' as well, B is overstated and C understated.",
  "No SHA package exists for lipomas smaller than 3.5 x 3.5 cm, so category A has no observed utilization. Its SHA-anchored figure is DERIVED from the literature indication-weighted size ratio and is not an observation.",
  "The tracker model (M&M tracker, 8 methods) is an inpatient system and captures only a fraction of day-case lipoma excision; the SHA / tracker ratio shows the size of that gap.",
  "Reconciled target = the larger of the SHA-anchored estimate and the tracker-model median, so the target never falls below care already delivered.",
  "Tracker figures are read from the three procedure workbooks (INTERV-LIPOMA-Excision-*.R outputs); re-run those scripts first if their inputs change.")))
saveWorkbook(wb, OUT, overwrite = TRUE)
cat("\nSaved:", normalizePath(OUT), "\n")
