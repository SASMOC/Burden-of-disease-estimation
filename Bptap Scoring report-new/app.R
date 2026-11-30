## BPTAP Panel Scoring Report -- data load + companion workbook
## The slide deck lives in presentation.R and is sourced at the bottom once
## the data objects below exist -- keeps the two output formats independent.
suppressPackageStartupMessages({
  if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
  pacman::p_load(tidyverse, readxl, lubridate, officer, openxlsx, scales, janitor)
})

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || is.na(a)) b else a

#########
source("config.R")
CONFIG$report_title <- "Panel Scoring Report"

#######
##Palette
BPTAP <- list(
  ink       = "#132A3A", ink_soft = "#526775",
  navy      = "#0E3A53", navy_d   = "#082537",
  teal      = "#1B8A8A", teal_d   = "#0F5C5C",
  gold      = "#D19A34",
  paper     = "#F4F6F5", paper2   = "#E9EDEC",
  line      = "#D7DEDD",
  white     = "#FFFFFF",
  scale_lo  = "#F8696B", scale_mid = "#FFEB84", scale_hi = "#63BE7B"
)

# criteria columns as they land after janitor::clean_names(), mapped to their
# full display labels for the workbook
CRITERIA <- c(
  clinical_effectiveness                                    = "Clinical effectiveness",
  safety                                                     = "Safety",
  quality                                                    = "Quality",
  burden_of_disease_morbidity                                = "Burden (morbidity)",
  burden_of_disease_mortality                                = "Burden (mortality)",
  incidence_or_occurrence_of_diseases                        = "Incidence",
  equity                                                      = "Equity",
  cost_effectiveness                                         = "Cost-effectiveness",
  budgetary_impact_and_affordability_of_intervention         = "Budget impact",
  feasibility_of_implementation_of_the_intervention          = "Feasibility",
  catastrophic_health_expenditure                            = "Catastrophic expenditure",
  access_to_healthcare                                       = "Access to healthcare",
  congruence_with_existing_priorities_in_the_health_sector   = "Congruence w/ priorities"
)

# dplyr::rename(!!!x) wants names(x) = new column name, x = old column name --
# the opposite orientation to CRITERIA (old -> label), so flip it once here
CRITERIA_RENAME <- setNames(names(CRITERIA), CRITERIA)

message("Config loaded. Report date: ", CONFIG$report_date)

#######
##Data
## Evidence tracks every intervention x service combination the panel *plans* to
## review (package, service, phase). Scores only covers what has actually been
## scored so far -- the two are joined on `reference` so the score table can be
## grouped by package even though "package" only lives in the Evidence file.
## Rows with no package assigned aren't a real package to report on, so they're
## dropped up front rather than carried through as an "Unspecified" tab.

load_evidence <- function(path = CONFIG$evidence_file) {
  raw <- suppressMessages(
    readxl::read_excel(path, sheet = "Evidence", range = readxl::cell_cols("A:E"), col_types = "text")
  )
  raw %>%
    dplyr::rename(reference = Reference, intervention = Name, package = Package,
                   service = Service, phase = Phase) %>%
    dplyr::filter(!is.na(reference), reference != "", !is.na(package), package != "") %>%
    dplyr::mutate(dplyr::across(c(intervention, package, service), stringr::str_squish))
}

## Individual reviewer scores -- one row per reviewer per service, the same
## raw log reviewer_coverage.R uses for coverage tracking. This is the source
## of truth for the panel average: the workbook's own pre-aggregated "Scores"
## sheet is deliberately not used, because it collapses across reviewers
## before we ever see it and can't tell us how many people actually sit
## behind any one criterion's average.
load_raw_scores <- function(path = CONFIG$scores_file) {
  raw <- suppressMessages(readxl::read_excel(path, sheet = "All scores"))
  raw %>%
    janitor::clean_names() %>%
    dplyr::mutate(
      date         = lubridate::dmy(date),
      reference    = stringr::str_squish(reference),
      service      = stringr::str_squish(service),
      intervention = stringr::str_squish(intervention),
      reviewer     = stringr::str_squish(reviewer)
    )
}

## One row per service: each criterion is the mean of that criterion's
## non-blank reviewer scores. Reviewers don't all score every criterion for a
## service -- some leave individual criteria blank while scoring the rest --
## so a blank only drops that reviewer from THAT criterion's average, never
## from the whole service, and never counts as a 0. `reviewers` is the total
## distinct reviewers who scored the service at all; a criterion's own
## average can rest on fewer than that (see criteria_coverage() below).
average_scores <- function(raw) {
  raw %>%
    dplyr::group_by(reference, intervention, service) %>%
    dplyr::summarise(
      date      = dplyr::first(date),
      reviewers = dplyr::n_distinct(reviewer),
      dplyr::across(dplyr::all_of(names(CRITERIA)), ~ round(mean(.x, na.rm = TRUE), 2)),
      .groups = "drop"
    ) %>%
    dplyr::mutate(dplyr::across(dplyr::all_of(names(CRITERIA)), ~ dplyr::na_if(.x, NaN)))
}

## how many reviewers actually scored each criterion, per service -- the
## `reviewers` headcount above is one number for the whole service and can't
## show that e.g. Safety's average is over 7 people while Equity's is only
## over 4 for that same service
criteria_coverage <- function(raw) {
  raw %>%
    dplyr::group_by(reference, intervention, service) %>%
    dplyr::summarise(
      dplyr::across(dplyr::all_of(names(CRITERIA)), ~ sum(!is.na(.x))),
      .groups = "drop"
    )
}

package_lookup <- function(evidence) {
  evidence %>% dplyr::distinct(reference, package)
}

scored_table <- function(scores, pkg_lookup) {
  scores %>%
    dplyr::inner_join(pkg_lookup, by = "reference") %>%
    dplyr::arrange(package, service, intervention) %>%
    dplyr::select(package, service, intervention, reference, date, reviewers,
                  dplyr::all_of(names(CRITERIA)))
}

## counts scored coverage from `scored` (already inner-joined to evidence's
## package scope), not the raw `scores` file -- a handful of scored references
## have no package assigned, or aren't in the evidence file at all, and
## counting those against evidence's totals made "scored" exceed the total
overview_stats <- function(evidence, scored) {
  list(
    n_packages              = dplyr::n_distinct(evidence$package),
    n_services               = dplyr::n_distinct(evidence$service),
    n_interventions          = dplyr::n_distinct(evidence$reference),
    n_services_scored        = dplyr::n_distinct(scored$service),
    n_interventions_scored   = dplyr::n_distinct(scored$reference)
  )
}

package_summary <- function(evidence, scored) {
  ev_summary <- evidence %>%
    dplyr::group_by(package) %>%
    dplyr::summarise(interventions = dplyr::n_distinct(reference),
                     services = dplyr::n_distinct(service), .groups = "drop")

  sc_summary <- scored %>%
    dplyr::group_by(package) %>%
    dplyr::summarise(services_scored = dplyr::n_distinct(service), .groups = "drop")

  ev_summary %>%
    dplyr::left_join(sc_summary, by = "package") %>%
    dplyr::mutate(
      services_scored = tidyr::replace_na(services_scored, 0),
      pct_scored = services_scored / services
    ) %>%
    dplyr::arrange(dplyr::desc(interventions))
}

######
##Excel output
## One tab per package: just the average panel score per service, highest
## total first. Package-level counts live on the Overview tab, not repeated
## here.

style_header <- openxlsx::createStyle(
  fontColour = "#FFFFFF", fgFill = BPTAP$navy, textDecoration = "bold",
  halign = "center", valign = "center", wrapText = TRUE, border = "TopBottom"
)
style_title    <- openxlsx::createStyle(fontSize = 16, textDecoration = "bold", fontColour = BPTAP$navy)
style_section  <- openxlsx::createStyle(fontSize = 12, textDecoration = "bold", fontColour = BPTAP$navy)
style_pct      <- openxlsx::createStyle(numFmt = "0%")
style_date     <- openxlsx::createStyle(numFmt = "dd mmm yyyy")

# Excel sheet names cap out at 31 characters and reject : \ / ? * [ ] -- trim
# to the last whole word inside that limit instead of chopping mid-word, and
# disambiguate on collision (won't happen with today's packages, but data changes)
sheet_name_for <- function(pkg, used) {
  nm <- stringr::str_squish(pkg)
  nm <- stringr::str_replace_all(nm, "[:\\\\/?*\\[\\]]", "-")
  if (nchar(nm) > 31) {
    nm <- substr(nm, 1, 31)
    nm <- stringr::str_replace(nm, "\\s+\\S*$", "")
  }
  nm <- substr(stringr::str_squish(nm), 1, 31)
  orig <- nm
  i <- 2
  while (nm %in% used) {
    suffix <- paste0(" ", i)
    nm <- paste0(substr(orig, 1, 31 - nchar(suffix)), suffix)
    i <- i + 1
  }
  nm
}

write_overview_sheet <- function(wb, stats, pkg_summary) {
  openxlsx::addWorksheet(wb, "Overview")
  openxlsx::writeData(wb, "Overview", CONFIG$report_title, startCol = 1, startRow = 1)
  openxlsx::addStyle(wb, "Overview", style_title, rows = 1, cols = 1)
  openxlsx::writeData(wb, "Overview", sprintf("As of %s", format(CONFIG$report_date, "%d %B %Y")), startCol = 1, startRow = 2)

  kpi <- tibble::tribble(
    ~metric, ~value,
    "Packages tracked", stats$n_packages,
    "Services in scope", stats$n_services,
    "Interventions in scope", stats$n_interventions,
    "Services scored so far", stats$n_services_scored,
    "Interventions scored so far", stats$n_interventions_scored
  )
  openxlsx::writeDataTable(wb, "Overview", kpi, startRow = 4, tableStyle = "TableStyleMedium2")

  openxlsx::writeDataTable(wb, "Overview", pkg_summary, startRow = 4 + nrow(kpi) + 3, tableStyle = "TableStyleMedium2")
  pct_row <- 4 + nrow(kpi) + 3 + 1
  openxlsx::addStyle(wb, "Overview", style_pct,
                     rows = pct_row:(pct_row + nrow(pkg_summary) - 1),
                     cols = which(names(pkg_summary) == "pct_scored"), gridExpand = TRUE)
  openxlsx::setColWidths(wb, "Overview", cols = 1:6, widths = c(38, 14, 12, 12, 14, 12))
}

## every scored service across every package, ranked by total score --
## the cross-package leaderboard the per-package tabs don't give you
ranking_table <- function(scored) {
  scored %>%
    dplyr::mutate(Total = round(rowSums(dplyr::across(dplyr::all_of(names(CRITERIA))), na.rm = TRUE), 2)) %>%
    dplyr::arrange(dplyr::desc(Total)) %>%
    dplyr::transmute(
      Rank = dplyr::row_number(),
      Reference = reference,
      Intervention = intervention,
      Service = service,
      Package = package,
      Reviewers = reviewers,
      Total = Total
    )
}

write_ranking_sheet <- function(wb, scored) {
  openxlsx::addWorksheet(wb, "Ranking")
  openxlsx::writeData(wb, "Ranking", "Ranking -- all services by total panel score", startCol = 1, startRow = 1)
  openxlsx::addStyle(wb, "Ranking", style_title, rows = 1, cols = 1)
  openxlsx::writeData(wb, "Ranking", sprintf("As of %s", format(CONFIG$report_date, "%d %B %Y")), startCol = 1, startRow = 2)

  ranking <- ranking_table(scored)
  table_row <- 4
  openxlsx::writeDataTable(wb, "Ranking", ranking, startRow = table_row, tableStyle = "TableStyleMedium2")
  openxlsx::addStyle(wb, "Ranking", style_header, rows = table_row, cols = seq_along(ranking), gridExpand = TRUE)
  openxlsx::freezePane(wb, "Ranking", firstActiveRow = table_row + 1, firstActiveCol = 2)

  if (nrow(ranking) > 0) {
    openxlsx::conditionalFormatting(
      wb, "Ranking", cols = which(names(ranking) == "Total"),
      rows = (table_row + 1):(table_row + nrow(ranking)),
      type = "colourScale", style = c(BPTAP$scale_lo, BPTAP$scale_mid, BPTAP$scale_hi)
    )
  }
  openxlsx::setColWidths(wb, "Ranking", cols = which(names(ranking) == "Rank"), widths = 8)
  openxlsx::setColWidths(wb, "Ranking", cols = which(names(ranking) == "Reference"), widths = 26)
  openxlsx::setColWidths(wb, "Ranking", cols = which(names(ranking) %in% c("Intervention", "Service", "Package")), widths = 30)
  openxlsx::setColWidths(wb, "Ranking", cols = which(names(ranking) %in% c("Reviewers", "Total")), widths = 12)
}

write_package_sheet <- function(wb, sheet, pkg, pkg_scores, pkg_coverage) {
  openxlsx::addWorksheet(wb, sheet)

  openxlsx::writeData(wb, sheet, pkg, startCol = 1, startRow = 1)
  openxlsx::addStyle(wb, sheet, style_title, rows = 1, cols = 1)
  openxlsx::writeData(wb, sheet, sprintf("As of %s", format(CONFIG$report_date, "%d %B %Y")), startCol = 1, startRow = 2)

  ## detail first -- average panel score per service (Reference, Intervention,
  ## Service), highest total score at the top
  openxlsx::writeData(wb, sheet, "Average panel score by service", startCol = 1, startRow = 4)
  openxlsx::addStyle(wb, sheet, style_section, rows = 4, cols = 1)

  score_display <- pkg_scores %>%
    dplyr::select(-package) %>%
    dplyr::rename(Reference = reference, Intervention = intervention, Service = service,
                  Date = date, Reviewers = reviewers, !!!CRITERIA_RENAME) %>%
    dplyr::select(Reference, Intervention, Service, Date, Reviewers, dplyr::all_of(unname(CRITERIA))) %>%
    dplyr::mutate(Total = round(rowSums(dplyr::across(dplyr::all_of(unname(CRITERIA))), na.rm = TRUE), 2)) %>%
    dplyr::arrange(dplyr::desc(Total))

  table_row <- 5
  openxlsx::writeDataTable(wb, sheet, score_display, startRow = table_row, tableStyle = "TableStyleMedium2")
  openxlsx::addStyle(wb, sheet, style_header, rows = table_row, cols = seq_along(score_display), gridExpand = TRUE)
  openxlsx::addStyle(wb, sheet, style_date,
                     rows = (table_row + 1):(table_row + nrow(score_display)),
                     cols = which(names(score_display) == "Date"))

  score_cols <- which(names(score_display) %in% CRITERIA)
  total_col  <- which(names(score_display) == "Total")
  if (nrow(score_display) > 0) {
    openxlsx::conditionalFormatting(
      wb, sheet, cols = c(score_cols, total_col), rows = (table_row + 1):(table_row + nrow(score_display)),
      type = "colourScale",
      style = c(BPTAP$scale_lo, BPTAP$scale_mid, BPTAP$scale_hi)
    )
  }
  openxlsx::setColWidths(wb, sheet, cols = 1:3, widths = 30)
  openxlsx::setColWidths(wb, sheet, cols = score_cols, widths = 13)
  openxlsx::setColWidths(wb, sheet, cols = total_col, widths = 10)

  ## how many reviewers each criterion's average above is actually over --
  ## can be lower than that row's `Reviewers` count when some scored the
  ## service overall but left individual criteria blank
  coverage_row <- table_row + nrow(score_display) + 3
  openxlsx::writeData(wb, sheet, "Reviewers per criterion", startCol = 1, startRow = coverage_row)
  openxlsx::addStyle(wb, sheet, style_section, rows = coverage_row, cols = 1)

  coverage_display <- pkg_coverage %>%
    dplyr::select(-package) %>%
    dplyr::rename(Reference = reference, Intervention = intervention, Service = service, !!!CRITERIA_RENAME) %>%
    dplyr::select(Reference, Intervention, Service, dplyr::all_of(unname(CRITERIA))) %>%
    dplyr::arrange(Reference, Intervention, Service)

  coverage_table_row <- coverage_row + 1
  openxlsx::writeDataTable(wb, sheet, coverage_display, startRow = coverage_table_row, tableStyle = "TableStyleMedium2")
  openxlsx::addStyle(wb, sheet, style_header, rows = coverage_table_row, cols = seq_along(coverage_display), gridExpand = TRUE)
}

build_workbook <- function(stats, pkg_summary, scored, coverage) {
  wb <- openxlsx::createWorkbook()
  write_overview_sheet(wb, stats, pkg_summary)
  write_ranking_sheet(wb, scored)

  used_names <- c("Overview", "Ranking")
  for (i in seq_len(nrow(pkg_summary))) {
    pkg <- pkg_summary$package[i]
    sheet <- sheet_name_for(pkg, used_names)
    used_names <- c(used_names, sheet)
    write_package_sheet(wb, sheet, pkg,
                        scored %>% dplyr::filter(package == pkg),
                        coverage %>% dplyr::filter(package == pkg))
  }

  wb
}

######
##Render

evidence   <- load_evidence()
raw_scores <- load_raw_scores()
scores     <- average_scores(raw_scores)
pkg_lu     <- package_lookup(evidence)
scored     <- scored_table(scores, pkg_lu)
coverage   <- criteria_coverage(raw_scores) %>%
  dplyr::inner_join(pkg_lu, by = "reference") %>%
  dplyr::select(package, service, intervention, reference, dplyr::all_of(names(CRITERIA)))
stats      <- overview_stats(evidence, scored)
pkg_sum    <- package_summary(evidence, scored)

wb <- build_workbook(stats, pkg_sum, scored, coverage)
xlsx_path <- file.path(CONFIG$output_dir, "BPTAP_Panel_Scoring_Report.xlsx")
openxlsx::saveWorkbook(wb, xlsx_path, overwrite = TRUE)
message("Wrote ", xlsx_path)

source("presentation.R")

## Reviewer coverage ("who has/hasn't scored what") is a separate report with
## its own data load and output file. It stays runnable standalone (Rscript
## reviewer_coverage.R) -- sourcing it here just means a single `Rscript app.R`
## produces every report in one run.
source("reviewer_coverage.R")
