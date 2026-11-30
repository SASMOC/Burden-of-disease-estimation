# Spinal fusion with implants: level proportions (II, III, IV) from SHA utilization and SHA-19 claims
suppressMessages({library(readxl); library(dplyr); library(stringr); library(tidyr); library(openxlsx)})

f_util <- "claims data /Aggregated_utilization_data_Jul2025-Jun2026-services.xlsx"
f_s19  <- "claims data /SHA-19_Surgical_by_Intervention_County_Year_Gender_Age_data.xlsx"
OUT    <- file.path("Outputs", paste0("spinal fusion levels SHA_", format(Sys.Date(), "%Y%m%d"), ".xlsx"))
pr     <- function(x, tot) round(100 * x / tot, 1)

LV <- tibble(Level = c("I level", "II level", "III level", "IV level"),
             Code = c(NA, "SHA-19-295", "SHA-19-296", "SHA-19-297"),
             Util_name = c(NA, "Spinal fusions with implants II level",
                           "Spinal fusions with implants III level", "Spinal fusions with implants IV level"))

# 1. Utilization (Jul 2025 - Jun 2026)
u <- read_excel(f_util, sheet = 1); names(u) <- c("icd", "name", "patients", "encounters"); u <- u |> filter(!is.na(name))
util <- LV |> left_join(u |> select(name, icd, patients, encounters), by = c("Util_name" = "name")) |>
  transmute(Level, `ICD code` = icd, `Unique patients` = patients, Encounters = encounters,
            `Share of patients (%)` = pr(patients, sum(patients, na.rm = TRUE)),
            Note = if_else(Level == "I level", "No SHA package", ""))

# 2. SHA-19 summary
rd <- function(sheet, skip) { s <- suppressMessages(read_excel(f_s19, sheet = sheet, col_names = FALSE, skip = skip))
  nm <- as.character(unlist(s[1, ])); s <- s[-1, ]; names(s) <- nm; s }
sm <- rd("Summary", 3) |> filter(!is.na(`Intervention code`), `Intervention code` %in% LV$Code) |>
  mutate(across(c(Claims, `Unique beneficiaries`, `Approved amount (KES)`), as.numeric))
s19 <- LV |> left_join(sm, by = c("Code" = "Intervention code")) |>
  transmute(Level, `Package code` = Code, Claims, `Unique beneficiaries`,
            `Share of claims (%)` = pr(Claims, sum(Claims, na.rm = TRUE)),
            `Approved amount (KES)`, `Approved per claim (KES)` = round(`Approved amount (KES)` / Claims),
            Note = if_else(Level == "I level", "No SHA package", ""))

# 3. Detail
d <- rd("County-Year-Gender-Age", 3) |> filter(`Intervention code` %in% LV$Code) |>
  left_join(LV |> select(Level, Code), by = c("Intervention code" = "Code"))
agec <- names(d)[7:25]; d <- d |> mutate(across(c(all_of(agec), `Total claims`), as.numeric))
mix <- function(x, key) x |> group_by(across(all_of(key)), Level) |> summarise(n = sum(`Total claims`), .groups = "drop") |>
  group_by(across(all_of(key))) |> mutate(Total = sum(n), Pct = pr(n, Total)) |> ungroup() |>
  pivot_wider(id_cols = c(all_of(key), Total), names_from = Level, values_from = c(n, Pct), values_fill = 0)
by_year <- mix(d, "Year"); by_sex <- mix(d, "Gender")
by_cty  <- mix(d, "County") |> arrange(desc(Total)) |> mutate(`Share of all fusions (%)` = pr(Total, sum(Total)))
al <- d |> pivot_longer(all_of(agec), names_to = "Age band", values_to = "Claims") |>
  group_by(`Age band`, Level) |> summarise(n = sum(Claims, na.rm = TRUE), .groups = "drop") |>
  mutate(`Age band` = factor(`Age band`, agec))
by_age <- al |> group_by(`Age band`) |> mutate(Total = sum(n), Pct = pr(n, Total)) |> ungroup() |>
  pivot_wider(id_cols = c(`Age band`, Total), names_from = Level, values_from = c(n, Pct), values_fill = 0) |> arrange(`Age band`)
age_dist <- al |> group_by(Level) |> mutate(`% of level's claims` = pr(n, sum(n))) |> ungroup() |>
  select(-n) |> pivot_wider(names_from = Level, values_from = `% of level's claims`) |> arrange(`Age band`)

# 4. Proportions to carry into models
prop <- tibble(Level = LV$Level,
  `Utilization Jul25-Jun26 (%)` = util$`Share of patients (%)`,
  `SHA-19 claims Oct24-Sep26 (%)` = s19$`Share of claims (%)`) |>
  mutate(`Proportion used (SHA-19 claims)` = round(`SHA-19 claims Oct24-Sep26 (%)` / 100, 3))

notes <- tibble(Note = c(
  "Spinal fusions with implants are split by SHA into II, III and IV level packages. No I level (single-level) package exists in either dataset, so shares cover II-IV only.",
  "Utilization: Aggregated_utilization_data_Jul2025-Jun2026-services.xlsx (unique patients, 12 months).",
  "SHA-19: Admissions 01 Oct 2024 to 07 Sep 2026, all claim statuses combined; 2026 is a partial year.",
  "Package codes: SHA-19-295 (II level), SHA-19-296 (III level), SHA-19-297 (IV level).",
  "Age groups under 20 and over 79 have few claims; their percentages are unreliable.",
  "Related packages not in the level split: anterior cervical fusion (SHA-19-275), arthrodesis of vertebral joints (SHA-19-409)."))

wb <- createWorkbook(); hs <- createStyle(textDecoration = "bold", fgFill = "#084887", fontColour = "#FFFFFF", wrapText = TRUE)
add <- function(nm, x) { addWorksheet(wb, nm); writeData(wb, nm, x, headerStyle = hs); setColWidths(wb, nm, 1:ncol(x), "auto"); freezePane(wb, nm, firstRow = TRUE) }
add("Proportions", prop); add("Utilization", util); add("SHA19_Summary", s19)
add("By_Year", by_year); add("By_Sex", by_sex); add("By_Age", by_age); add("Age_Distribution", age_dist)
add("By_County", by_cty); add("Notes", notes)
saveWorkbook(wb, OUT, overwrite = TRUE); cat("Saved", OUT, "\n"); print(prop)
