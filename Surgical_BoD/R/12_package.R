# =============================================================================
# 12_package.R - selected surgical package from the Google Sheet (--package)
# =============================================================================
# Reads the tabs CFG$gsheet_tabs ("Specialized Surgeries", "Major Surgeries")
# of the Google Sheet CFG$gsheet_id, downloaded fresh on every run (the cached
# copy is used if the download fails). Conditions and ICD-11 codes are those
# entered by the team:
#   - codes are collected from the ICD-11 column and any cell to its right
#     (entries sometimes drift a few columns);
#   - every code is checked against the ICD-11 list (icd11_cleaned_fixed_codes.xlsx):
#     codes not in the list are excluded and reported;
#   - a valid code whose official name shares no word with the condition text is
#     kept but flagged "possible mismatch - review";
#   - rows with no valid code yet use the pipeline mapping for the same
#     intervention (unique_interventions), flagged "awaiting human codes"
#     (CFG$pkg_fallback = FALSE leaves them out instead).
# The validation table is written to the package outputs ("ICD validation").
# =============================================================================

ICD_RX <- "\\b([0-9A-HJ-NP-Z][A-HJ-NP-Z][0-9][0-9A-HJ-NP-Z](?:\\.[0-9A-Z]{1,3})?)\\b"

load_icd_list <- function() {
  read_excel(CFG$icd_list, sheet = "icd11_cleaned", col_types = "text") |>
    transmute(code = str_trim(Code), name = coalesce(Level6, Level5, Level4, Level3)) |>
    filter(!is.na(code)) |> distinct(code, .keep_all = TRUE)
}

download_package <- function() {
  f <- file.path(CFG$cache_dir, "package_sheet.xlsx")
  url <- sprintf("https://docs.google.com/spreadsheets/d/%s/export?format=xlsx", CFG$gsheet_id)
  tmp <- tempfile(fileext = ".xlsx")
  ok <- tryCatch({ download.file(url, tmp, mode = "wb", quiet = TRUE, method = "libcurl")
    length(readxl::excel_sheets(tmp)) > 0 }, error = function(e) FALSE, warning = function(w) FALSE)
  if (ok) { file.copy(tmp, f, overwrite = TRUE); cat("  Google Sheet downloaded:", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n") }
  else if (file.exists(f)) cat("  Google Sheet download failed - using cached copy from", format(file.mtime(f)), "\n")
  else stop("Cannot download the Google Sheet (is it shared 'Anyone with the link'?) and no cached copy exists.")
  f
}

words <- function(x) unique(str_extract_all(str_to_lower(x), "[a-z]{4,}")[[1]])

read_package <- function() {
  use_rows <- exists("PKG_ROWS_FUN", inherits = TRUE)   # run_gs4.R supplies its own rows (other Google Sheet)
  f <- if (use_rows) NA_character_ else download_package()
  icd <- load_icd_list()
  main <- read_mapping()                          # pipeline mapping, used as fallback
  rows <- if (use_rows) PKG_ROWS_FUN() else map_dfr(CFG$gsheet_tabs, function(tab) {
    x <- read_excel(f, sheet = tab, col_types = "text", .name_repair = "minimal")
    nm <- str_squish(names(x))
    ci <- which(str_detect(nm, regex("indication|condition", TRUE)))[1]
    take <- function(p) { j <- which(str_detect(nm, regex(p, TRUE)))[1]; if (is.na(j)) rep(NA_character_, nrow(x)) else x[[j]] }
    tail_txt <- apply(x[, seq(ci + 1, ncol(x)), drop = FALSE], 1, function(r) paste(na.omit(r), collapse = " ; "))
    tibble(package_tab = tab, intervention = str_squish(take("^intervention_name$")),
           specialty = take("^specialty$"), complexity = take("^complexity$"),
           sha_surgeries = as.numeric(take("number_of_surgeries")),
           sha_episodes = as.numeric(take("number_of_patient_episodes")),
           sha_households = as.numeric(take("number_of_households")),
           sha_budget_kes = as.numeric(take("total_budget_impact")),
           condition_human = str_squish(x[[ci]]), code_text = tail_txt) |>
      filter(!is.na(intervention), intervention != "")
  }) |> mutate(no = row_number())

  # condition text is a comma-separated list in the same order as the codes: pair them by position
  val <- rows |> mutate(code = str_extract_all(str_to_upper(code_text), ICD_RX),
                        parts = map(condition_human, ~ if (is.na(.x)) character(0) else
                          str_squish(str_split(.x, ",(?![^()]*\\))")[[1]])),
                        condition_for_code = map2(code, parts, ~ if (length(.y) == length(.x)) .y else rep(NA_character_, length(.x)))) |>
    dplyr::select(no, package_tab, intervention, condition_human, code, condition_for_code) |>
    unnest(c(code, condition_for_code)) |>
    distinct(no, code, .keep_all = TRUE) |>
    left_join(icd, by = "code") |>
    mutate(status = if_else(is.na(name), "not in ICD-11 list - excluded", "valid"),
           overlap = map2_int(name, condition_human, function(n, c)
             if (is.na(n) || is.na(c)) NA_integer_ else length(intersect(words(n), words(c)))),
           review = case_when(status != "valid" ~ "fix code",
                              is.na(condition_human) ~ "no condition text - check code",
                              overlap == 0 ~ "possible mismatch - review",
                              TRUE ~ "")) |>
    dplyr::select(no, package_tab, intervention, condition_human, code, condition_for_code, official_name = name, status, review)
  # manual overrides on top of the sheet (inputs/package_code_overrides.csv)
  of <- file.path(CFG$input_dir, "package_code_overrides.csv")
  if (file.exists(of)) {
    ov <- read_csv(of, show_col_types = FALSE)
    for (k in seq_len(nrow(ov))) {
      ids <- rows$no[str_detect(rows$intervention, fixed(ov$intervention_pattern[k], ignore_case = TRUE))]
      if (!is.na(ov$remove_code[k]) && identical(ov$remove_code[k], ov$add_code[k])) {   # reviewed, code is right
        hit <- val$no %in% ids & val$code %in% ov$remove_code[k] & val$status == "valid"
        val$review[hit] <- ov$reason[k]; next
      }
      if (!is.na(ov$remove_code[k])) {
        hit <- val$no %in% ids & val$code %in% ov$remove_code[k]
        val$status[hit] <- "replaced by override"; val$review[hit] <- ov$reason[k]
      }
      if (!is.na(ov$add_code[k])) for (i in ids) val <- bind_rows(val, tibble(
        no = i, package_tab = rows$package_tab[rows$no == i], intervention = rows$intervention[rows$no == i],
        condition_human = rows$condition_human[rows$no == i], code = ov$add_code[k],
        condition_for_code = icd$name[match(ov$add_code[k], icd$code)], official_name = icd$name[match(ov$add_code[k], icd$code)],
        status = if_else(ov$add_code[k] %in% icd$code, "valid", "not in ICD-11 list - excluded"), review = paste("corrected code:", ov$reason[k])))
    }
  }
  good <- val |> filter(status == "valid") |> group_by(no) |>
    summarise(icd_human = paste(unique(code), collapse = "; "), .groups = "drop")

  map <- rows |> left_join(good, by = "no") |>
    left_join(main |> dplyr::select(intervention, condition_main = condition, icd_main = icd, description,
                                    pop_in_need, target_pop), by = "intervention") |>
    mutate(icd_main = if_else(icd_main %in% c(NA, "N/A"), NA_character_, icd_main),
           icd_source = case_when(!is.na(icd_human) ~ "human (Google Sheet)",
                                  CFG$pkg_fallback & !is.na(icd_main) ~ "pipeline mapping (awaiting human codes)",
                                  TRUE ~ "no codes - not estimated"),
           icd = case_when(!is.na(icd_human) ~ icd_human,
                           CFG$pkg_fallback ~ icd_main),
           condition = case_when(!is.na(icd_human) ~ coalesce(condition_human, condition_main),
                                 TRUE ~ coalesce(condition_main, condition_human)),
           is_intervention = !is.na(icd)) |>
    dplyr::select(no, intervention, condition, icd, description, pop_in_need, target_pop,
                  specialty, complexity, sha_surgeries, sha_episodes, sha_households, sha_budget_kes, is_intervention,
                  package_tab, icd_source)
  PKG_VALIDATION <<- val
  PKG_MAP <<- map
  cat("  package interventions:", nrow(map), "| human codes:", sum(map$icd_source == "human (Google Sheet)"),
      "| awaiting human codes (fallback):", sum(map$icd_source == "pipeline mapping (awaiting human codes)"),
      "| codes corrected:", sum(val$status == "replaced by override"),
      "| invalid codes excluded:", sum(val$status == "not in ICD-11 list - excluded"),
      "| possible mismatches:", sum(val$review == "possible mismatch - review"), "\n")
  map
}

write_package_validation <- function() {
  f <- list.files(CFG$out_dir, "^Surgical_BoD_National_.*\\.xlsx$", full.names = TRUE)[1]
  if (is.na(f)) return(invisible())
  wb <- loadWorkbook(f)
  if ("ICD validation" %in% names(wb)) removeWorksheet(wb, "ICD validation")
  if ("Package mapping" %in% names(wb)) removeWorksheet(wb, "Package mapping")
  add_tab(wb, "Package mapping", PKG_MAP, c(6, 45, 45, 40, 30, 20, 20, 18, 12, 12, 12, 12, 10, 20, 34), 2)
  add_tab(wb, "ICD validation", PKG_VALIDATION, c(6, 20, 45, 45, 12, 45, 26, 28), 3)
  saveWorkbook(wb, f, overwrite = TRUE)
  cat("  package mapping and ICD validation written to", f, "\n")
}

# ---- package vs SHA claims ---------------------------------------------------
# Per intervention: SHA-19 claims from the sheet (surgeries, patient episodes,
# households, budget impact; Oct 2024 - Jul 2026, annualised x 12/CFG$sha_months),
# SHA3 patients with the condition, and the estimated target population
# (M1b, M7 Bayesian, triangulated; 95% intervals) -> coverage, unmet need and
# the yearly budget to cover the full need at the current cost per episode.
package_vs_claims <- function(inp, grp, bod) {
  f12 <- 12 / CFG$sha_months
  L <- bod$long |> filter(level == "national", measure == "cases", group_type == "Intervention",
                          source %in% c("M1b_Level4_6", "Bayesian", "Triangulated", "Claims_SHA3"))
  est <- L |> dplyr::select(no, source, value, lo, hi, tri_source) |>
    pivot_wider(names_from = source, values_from = c(value, lo, hi, tri_source)) |>
    dplyr::select(where(~ !all(is.na(.x))))
  g <- function(n) if (n %in% names(est)) est[[n]] else NA_real_
  x <- inp$map |> filter(is_intervention) |>
    dplyr::select(no, package_tab, intervention, specialty, complexity, icd_source, condition, icd,
                  sha_surgeries, sha_episodes, sha_households, sha_budget_kes) |>
    left_join(est, by = "no")
  x <- x |> transmute(
    no, `Package tab` = package_tab, Intervention = intervention, Specialty = specialty, Complexity = complexity,
    `ICD-11 source` = icd_source, `Condition / indication` = condition, `ICD-11 codes` = icd,
    `SHA surgeries/yr` = sha_surgeries * f12, `SHA patient episodes/yr` = sha_episodes * f12,
    `SHA households/yr` = sha_households * f12, `SHA budget impact KES/yr` = sha_budget_kes * f12,
    `Cost per episode KES` = sha_budget_kes / sha_episodes,
    `SHA3 patients with condition/yr` = g("value_Claims_SHA3"),
    `Target pop/yr - M1b Level 4-6` = g("value_M1b_Level4_6"), `M1b lower 95%` = g("lo_M1b_Level4_6"), `M1b upper 95%` = g("hi_M1b_Level4_6"),
    `Target pop/yr - M7 Bayesian` = g("value_Bayesian"), `M7 lower 95% CrI` = g("lo_Bayesian"), `M7 upper 95% CrI` = g("hi_Bayesian"),
    `Target pop/yr - Triangulated` = g("value_Triangulated"), `Triangulated lower 95%` = g("lo_Triangulated"),
    `Triangulated upper 95%` = g("hi_Triangulated"), `Triangulated from` = SRC_LAB[g("tri_source_Triangulated")],
    `SHA coverage % of need` = 100 * `SHA patient episodes/yr` / `Target pop/yr - Triangulated`,
    `Unmet need/yr (need - SHA episodes)` = pmax(`Target pop/yr - Triangulated` - `SHA patient episodes/yr`, 0),
    `Budget to cover full need KES/yr` = `Target pop/yr - Triangulated` * `Cost per episode KES`,
    `Additional budget vs current KES/yr` = `Budget to cover full need KES/yr` - `SHA budget impact KES/yr`) |>
    mutate(across(where(is.numeric) & !matches("^no$|%"), ~ round(.x)), across(matches("%"), ~ round(.x, 1)))
  tot <- x |> group_by(`Package tab`) |>
    summarise(Interventions = n(), across(c(`SHA patient episodes/yr`, `SHA budget impact KES/yr`,
                                            `Target pop/yr - Triangulated`, `Unmet need/yr (need - SHA episodes)`,
                                            `Budget to cover full need KES/yr`), ~ sum(.x, na.rm = TRUE)), .groups = "drop") |>
    mutate(`SHA coverage % of need` = round(100 * `SHA patient episodes/yr` / `Target pop/yr - Triangulated`, 1))
  list(detail = x, totals = tot)
}

write_package_claims <- function(inp, grp, bod) {
  pc <- package_vs_claims(inp, grp, bod)
  cdir <- file.path(CFG$out_dir, "charts")
  p <- pc$detail |> filter(!is.na(`Target pop/yr - Triangulated`)) |>
    mutate(Intervention = fct_reorder(str_trunc(Intervention, 50), `Target pop/yr - Triangulated`)) |>
    ggplot(aes(y = Intervention)) +
    geom_errorbar(aes(xmin = `Triangulated lower 95%`, xmax = `Triangulated upper 95%`), width = 0.3,
                  orientation = "y", colour = "#2a78b5") +
    geom_point(aes(x = `Target pop/yr - Triangulated`, colour = "Estimated need (triangulated, 95% interval)"), size = 2.4) +
    geom_point(aes(x = `SHA patient episodes/yr`, colour = "SHA claims: patient episodes/yr"), size = 2.4, shape = 17) +
    scale_colour_manual(values = c("Estimated need (triangulated, 95% interval)" = "#2a78b5",
                                   "SHA claims: patient episodes/yr" = "#e3a33b"), name = NULL) +
    scale_x_log10(labels = comma) + facet_grid(`Package tab` ~ ., scales = "free_y", space = "free_y") +
    labs(title = "Selected surgical package: estimated need vs SHA claims", x = "Per year (log scale)", y = NULL) +
    theme_bod + theme(legend.position = "top")
  ggsave(file.path(cdir, "package_vs_claims.png"), p, width = 12, height = 12, dpi = 150, bg = "white")
  for (f in list.files(CFG$out_dir, "^Surgical_BoD_(National|Methods_vs_Claims)_.*\\.xlsx$", full.names = TRUE)) {
    wb <- loadWorkbook(f)
    for (sh in c("Package vs Claims", "Package totals", "Package chart")) if (sh %in% names(wb)) removeWorksheet(wb, sh)
    add_tab(wb, "Package vs Claims", pc$detail, c(5, 20, 45, 22, 12, 30, 40, 30, rep(16, 22)), 3)
    add_tab(wb, "Package totals", pc$totals, 22, 1)
    addWorksheet(wb, "Package chart")
    insertImage(wb, "Package chart", file.path(cdir, "package_vs_claims.png"), width = 10, height = 10, units = "in")
    n <- length(names(wb)); worksheetOrder(wb) <- c(1, n - 2, n - 1, n, setdiff(seq_len(n), c(1, n - 2, n - 1, n)))
    saveWorkbook(wb, f, overwrite = TRUE)
  }
  cat("  package vs claims written (", nrow(pc$detail), "interventions )\n")
  invisible(pc)
}
