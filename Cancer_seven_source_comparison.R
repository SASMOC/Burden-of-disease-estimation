# Comparison across the seven data sets: (1) GLOBOCAN 2024, (2) IHME GBD 2023, (3) DHIS2/KHIS aggregate (new + revisit),
# (4) KHIS tracker (method-adjusted), (5) SHA claims and utilization, (6) KHIS treatment data (MOH 746 / MOH 711),
# (7) KNBS Vital Statistics Report 2024 (CRVS, with death-registration completeness).
suppressMessages({library(dplyr); library(tidyr); library(openxlsx)})
k <- readRDS("Cache/cancer_knbs_comparison.rds")
tm <- k$trk_y %>% filter(Year %in% 2023:2025)
all_cases <- round(mean(tm$Tracker_adj_cases)); all_deaths <- round(mean(tm$Tracker_adj_deaths))
cn <- c("Breast", "Cervical", "Prostate", "Colorectal", "Liver", "Five cancers", "All cancers")
D <- "–"
sc <- c("1 GLOBOCAN 2024", "2 IHME GBD 2023", "3 DHIS2/KHIS aggregate", "4 KHIS tracker (adjusted)", "5 SHA claims / utilization", "6 KHIS treatment data (MOH 746/711)", "7 KNBS vital statistics (CRVS)")
mk <- function(...) { m <- list(...); df <- as.data.frame(do.call(rbind, m), stringsAsFactors = FALSE); names(df) <- c("Cancer", sc); df }
f <- function(x) ifelse(is.na(x), D, formatC(x, format = "d", big.mark = ","))
five <- function(v) sum(v)
# ---- A. New cases / patients a year ------------------------------------------------------------
gc <- c(5822, 4294, 3601, 2525, 658); kn <- c(2234, 1700, 1238, 522, 187); ta <- c(2235, 3386, 2030, 1812, 566); sd <- c(8724, 3283, 9038, 2117, 340)  # SHA oncology claims, distinct patients annualised
A <- data.frame(Cancer = cn, `1 GLOBOCAN 2024` = c(gc, five(gc), 35867), `2 IHME GBD 2023` = NA, `3 DHIS2/KHIS aggregate` = c(kn, five(kn), NA),
  `4 KHIS tracker (adjusted)` = c(ta, five(ta), all_cases), `5 SHA claims / utilization` = c(sd, five(sd), 32556),
  `6 KHIS treatment data (MOH 746/711)` = c(rep(NA, 6), 28909), `7 KNBS vital statistics (CRVS)` = NA, check.names = FALSE)
A_note <- c("GLOBOCAN: modelled new cases", "IHME: incidence not yet exported", "DHIS2/KHIS: new cases 2025 (all-cancer new not reported by site)", "Tracker: method-adjusted cases, 2023-25 average",
            "SHA: oncology claims, distinct patients annualised (x1.2 from Jan-Oct 2025)", "Treatment: chemotherapy patients 2025 (all cancers)", "KNBS: deaths only")
# ---- B. Deaths a year ---------------------------------------------------------------------------
gd <- c(2882, 2606, 2199, 1481, 594); td <- c(775, 805, 472, 380, 550)
B <- data.frame(Cancer = cn, `1 GLOBOCAN 2024` = c(gd, five(gd), 22888), `2 IHME GBD 2023` = NA, `3 DHIS2/KHIS aggregate` = NA,
  `4 KHIS tracker (adjusted)` = c(td, five(td), all_deaths), `5 SHA claims / utilization` = NA, `6 KHIS treatment data (MOH 746/711)` = NA,
  `7 KNBS vital statistics (CRVS)` = c(rep(NA, 6), 19014), check.names = FALSE)
B2 <- data.frame(Measure = c("KNBS registered cancer deaths 2024 (facility 8,954 + community 10,060)", "KNBS scaled by death-registration completeness (44.8%)", "Tracker all-cancer deaths, adjusted (avg 2023-25)", "KNBS facility cancer deaths 2024 (counter-check of tracker)"),
  Deaths = c(19014, 42442, all_deaths, 8954), `Share of GLOBOCAN all-cancer deaths` = round(c(19014, 42442, all_deaths, 8954) / 22888, 2), check.names = FALSE)
# ---- C. Living with cancer / under treatment ---------------------------------------------------
gp <- c(13271, 11794, 6198, 5232, 951); gb <- c(72437, 57204, 11810, 9569, 1713); tp <- c(5095, 9300, 3494, 3755, 818); st <- c(8724, 3283, 9038, 2117, 340)
C <- data.frame(Cancer = cn, `1 GLOBOCAN 2024` = c(gp, five(gp), 76165), `2 IHME GBD 2023` = c(gb, five(gb), 238841), `3 DHIS2/KHIS aggregate` = c(15141, 9335, 9264, 3035, 702, 37477, NA),
  `4 KHIS tracker (adjusted)` = c(tp, five(tp), NA), `5 SHA claims / utilization` = c(st, five(st), 32556), `6 KHIS treatment data (MOH 746/711)` = c(rep(NA, 6), 28909),
  `7 KNBS vital statistics (CRVS)` = NA, check.names = FALSE)
C_note <- c("GLOBOCAN: 5-year prevalence", "IHME GBD: prevalence, all durations", "DHIS2/KHIS: new + revisit visits 2025 (visits, not people)", "Tracker: adjusted cases x GLOBOCAN prevalence per annual case",
            "SHA: oncology claims patients (annualised); utilization workbook shows 80,262 chemotherapy-medicines patients (all cancers)", "Treatment: chemotherapy patients 2025 (all cancers)", "KNBS: not applicable")
# ---- D. Share of GLOBOCAN (anchor) ----------------------------------------------------------------
share <- function(df, cols) { out <- df; for (cname in cols) out[[cname]] <- round(df[[cname]] / df[["1 GLOBOCAN 2024"]], 2); out }
A_share <- share(A, sc[c(3, 4, 5, 6)]) %>% dplyr::select(Cancer, all_of(sc[c(3, 4, 5, 6)]))
B_share <- share(B, sc[c(4, 7)]) %>% dplyr::select(Cancer, all_of(sc[c(4, 7)]))
C_share <- share(C, sc[c(2, 3, 4, 5, 6)]) %>% dplyr::select(Cancer, all_of(sc[c(2, 3, 4, 5, 6)]))
chk <- tibble(`Counter-check` = c("Registered cancer deaths (KNBS) vs GLOBOCAN deaths", "Completeness-adjusted KNBS vs GLOBOCAN deaths", "Method-adjusted tracker vs KNBS facility cancer deaths, 2022 / 2023 / 2024",
    "Five cancers' share of all-cancer deaths: tracker vs GLOBOCAN", "Cancer deaths by sex: KNBS male share vs GLOBOCAN male share vs tracker male share", "Cancer deaths aged 30-49: KNBS facility vs tracker", "County completeness vs tracker cancer deaths per 100,000 (Spearman)"),
  Result = c("19,014 vs 22,888: registered deaths already 83% of GLOBOCAN", "42,442 vs 22,888: 1.85x GLOBOCAN, an overshoot because registration is selective for cancer deaths (9.2% of registered vs 5.0% of expected deaths)",
    "0.75 / 1.32 / 1.08: the adjusted tracker reproduces KNBS facility cancer deaths within 8-32% (unadjusted: 0.34-0.52)", "32.8% (2024) vs 42.6%: the five cancers are under-represented in the tracker relative to other cancer sites",
    "KNBS 51.4% male (2024 registered) vs GLOBOCAN 40.8% vs tracker 48.4%", "KNBS facility 21.2% (1,896 of 8,954) vs tracker 22.8%", paste0("rho = ", round(k$rho, 2), ": counties with higher completeness show higher recorded cancer deaths; reporting rate matters")),
  Verdict = c("Consistent", "Upper bound only", "Supports the adjustment", "Partly consistent", "Registration skews male", "Consistent", "Reporting-rate effect confirmed"))
print(A); print(B2); print(chk)
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
if ("Seven_source_comparison" %in% names(wb)) removeWorksheet(wb, "Seven_source_comparison")
addWorksheet(wb, "Seven_source_comparison"); sh <- "Seven_source_comparison"
r <- 1; put <- function(title, df, note = NULL) { writeData(wb, sh, title, startRow = r); writeData(wb, sh, df, startRow = r + 1, headerStyle = hs); r <<- r + nrow(df) + 3
  if (!is.null(note)) { writeData(wb, sh, data.frame(Definition = note), startRow = r - 1, headerStyle = hs); r <<- r + length(note) + 2 } }
put("A. New cases or patients a year", A, A_note); put("B. Cancer deaths a year", B); put("B2. Deaths: KNBS, completeness adjustment and tracker", B2)
put("C. People living with cancer or under treatment", C, C_note)
put("D1. New cases as share of GLOBOCAN", A_share); put("D2. Deaths as share of GLOBOCAN", B_share); put("D3. Living with cancer / treated as share of GLOBOCAN 5-year prevalence", C_share)
put("E. Counter-checks across sources", chk)
setColWidths(wb, sh, 1:8, 26); setColWidths(wb, sh, 1, 52)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
