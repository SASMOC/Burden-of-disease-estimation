## Not Scored Report Details -- who has (and hasn't) scored what
## Standalone script: run with `Rscript reviewer_coverage.R`. Separate from
## app.R / presentation.R -- this is a panel-management view (per reviewer),
## not the scoring content view those two produce.
suppressPackageStartupMessages({
  if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
  pacman::p_load(tidyverse, readxl, lubridate, openxlsx, janitor)
})

#########
source("config.R")
CONFIG$report_title <- "Not Scored Report Details"

#######
##Palette
BPTAP <- list(
  navy       = "#0E3A53",
  ink        = "#132A3A", ink_soft = "#526775",
  scored_bg  = "#CDEFE0",
  gap_bg     = "#FBE1DF", gap_text = "#8C2F22",
  pct_lo     = "#F8696B", pct_mid = "#FFEB84", pct_hi = "#63BE7B"
)

message("Config loaded. Report date: ", CONFIG$report_date)

#######
##Data
## Evidence is the full universe of intervention x service review units --
## "package" only lives here. Units with no package assigned ("Unspecified")
## are out of scope for a per-package reviewer report, so they're dropped up
## front rather than carried through as their own tab.
load_evidence <- function(path = CONFIG$evidence_file) {
  raw <- suppressMessages(
    readxl::read_excel(path, sheet = "Evidence", range = readxl::cell_cols("A:E"), col_types = "text")
  )
  raw %>%
    dplyr::rename(reference = Reference, intervention = Name, package = Package,
                   service = Service, phase = Phase) %>%
    dplyr::filter(!is.na(reference), reference != "", !is.na(package), package != "") %>%
    dplyr::mutate(dplyr::across(c(intervention, package, service), stringr::str_squish)) %>%
    dplyr::distinct(reference, intervention, package, service)
}

## "All scores" is the individual-reviewer log (one row per reviewer per
## review unit) -- the roster of "every reviewer who has ever scored
## anything" and the coverage source both come from here, not "Scores"
## (which only carries a headcount, not who).
load_reviewer_log <- function(path = CONFIG$scores_file) {
  raw <- suppressMessages(readxl::read_excel(path, sheet = "All scores"))
  raw %>%
    janitor::clean_names() %>%
    dplyr::mutate(
      date      = lubridate::dmy(date),
      reference = stringr::str_squish(reference),
      service   = stringr::str_squish(service),
      reviewer  = stringr::str_squish(reviewer)
    ) %>%
    dplyr::distinct(reference, service, intervention, reviewer, date)
}

reviewer_roster <- function(log) sort(unique(log$reviewer))

## Evidence's (reference, service) list doesn't quite cover every unit that's
## actually been scored -- a handful of log rows use a service label ("General",
## mostly) that isn't one of that intervention's Evidence service rows. Rather
## than let those real scores silently vanish from the coverage grid, fold them
## in as extra units, using Evidence only for the reference -> package lookup.
review_units <- function(evidence, log) {
  pkg_lookup <- evidence %>% dplyr::distinct(reference, package)
  extra <- log %>%
    dplyr::distinct(reference, service, intervention) %>%
    dplyr::anti_join(evidence %>% dplyr::distinct(reference, service), by = c("reference", "service")) %>%
    dplyr::inner_join(pkg_lookup, by = "reference")

  dplyr::bind_rows(
    evidence %>% dplyr::distinct(reference, service, intervention, package),
    extra %>% dplyr::select(reference, service, intervention, package)
  )
}

## cross every review unit in scope against every known reviewer, then flag
## which combinations actually have a submitted score -- this is the single
## table everything else in the workbook is built from
build_coverage <- function(units, log, roster) {
  log_dates <- log %>% dplyr::select(reference, service, reviewer, date)
  tidyr::expand_grid(units, reviewer = roster) %>%
    dplyr::left_join(log_dates, by = c("reference", "service", "reviewer")) %>%
    dplyr::mutate(scored = !is.na(date)) %>%
    dplyr::arrange(package, service, intervention, reviewer)
}

package_order <- function(evidence) {
  evidence %>%
    dplyr::group_by(package) %>%
    dplyr::summarise(interventions = dplyr::n_distinct(reference), .groups = "drop") %>%
    dplyr::arrange(dplyr::desc(interventions)) %>%
    dplyr::pull(package)
}

######
##Excel output

style_header  <- openxlsx::createStyle(
  fontColour = "#FFFFFF", fgFill = BPTAP$navy, textDecoration = "bold",
  halign = "center", valign = "center", wrapText = TRUE, border = "TopBottom"
)
style_title   <- openxlsx::createStyle(fontSize = 16, textDecoration = "bold", fontColour = BPTAP$navy)
style_section <- openxlsx::createStyle(fontSize = 12, textDecoration = "bold", fontColour = BPTAP$navy)
style_pct     <- openxlsx::createStyle(numFmt = "0%")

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

## per-reviewer rollup for one package -- how many of that package's services
## each roster member has (and hasn't) scored
reviewer_summary <- function(pkg_coverage, roster) {
  n_services <- dplyr::n_distinct(pkg_coverage$reference, pkg_coverage$service)
  pkg_coverage %>%
    dplyr::group_by(reviewer) %>%
    dplyr::summarise(services_scored = sum(scored), .groups = "drop") %>%
    dplyr::right_join(tibble::tibble(reviewer = roster), by = "reviewer") %>%
    dplyr::mutate(
      services_scored = tidyr::replace_na(services_scored, 0L),
      services_total = n_services,
      services_not_scored = services_total - services_scored,
      pct_scored = services_scored / services_total
    ) %>%
    dplyr::arrange(dplyr::desc(services_scored))
}

## one row per service in the package -- how many of the roster have (and
## haven't) scored it. This is the quick "which services are thin on
## reviewers" view; service_gaps_by_reviewer() below is the actionable to-do list.
service_rollup <- function(pkg_coverage, roster) {
  n_roster <- length(roster)
  pkg_coverage %>%
    dplyr::group_by(reference, intervention, service) %>%
    dplyr::summarise(number_scored = sum(scored), .groups = "drop") %>%
    dplyr::mutate(number_not_scored = n_roster - number_scored) %>%
    dplyr::arrange(reference, intervention, service) %>%
    dplyr::rename(Reference = reference, Intervention = intervention, Service = service,
                  `Number scored` = number_scored, `Number not scored` = number_not_scored)
}

## the actual gap list, one block per reviewer -- who still needs to score
## what, so each person's outstanding work reads as its own list rather than
## being buried in one giant table sorted by service. Reviewers with nothing
## outstanding in this package are left out entirely. Ordered worst-behind
## first (most gaps at the top) so the biggest bottleneck is obvious.
service_gaps_by_reviewer <- function(pkg_coverage) {
  gaps <- pkg_coverage %>% dplyr::filter(!scored)
  reviewer_order <- gaps %>%
    dplyr::count(reviewer, sort = TRUE) %>%
    dplyr::pull(reviewer)

  lapply(reviewer_order, function(rv) {
    gaps %>%
      dplyr::filter(reviewer == rv) %>%
      dplyr::arrange(reference, intervention, service) %>%
      dplyr::transmute(Reference = reference, Intervention = intervention, Service = service)
  }) %>%
    setNames(reviewer_order)
}

write_package_sheet <- function(wb, sheet, pkg, pkg_coverage, roster) {
  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(wb, sheet, pkg, startCol = 1, startRow = 1)
  openxlsx::addStyle(wb, sheet, style_title, rows = 1, cols = 1)
  openxlsx::writeData(wb, sheet, sprintf("As of %s", format(CONFIG$report_date, "%d %B %Y")), startCol = 1, startRow = 2)

  ## 1. summary -- coverage by reviewer, counts only
  openxlsx::writeData(wb, sheet, "Summary -- coverage by reviewer", startCol = 1, startRow = 4)
  openxlsx::addStyle(wb, sheet, style_section, rows = 4, cols = 1)
  rsum <- reviewer_summary(pkg_coverage, roster) %>%
    dplyr::transmute(Reviewer = reviewer, `Services scored` = services_scored,
                     `Services not scored` = services_not_scored, `% scored` = pct_scored)
  sum_row <- 5
  openxlsx::writeDataTable(wb, sheet, rsum, startRow = sum_row, tableStyle = "TableStyleMedium2")
  openxlsx::addStyle(wb, sheet, style_pct, rows = (sum_row + 1):(sum_row + nrow(rsum)), cols = 4)

  ## 2. all services in the package, with a reviewer head count either way
  svc_row <- sum_row + nrow(rsum) + 3
  openxlsx::writeData(wb, sheet, "All services", startCol = 1, startRow = svc_row)
  openxlsx::addStyle(wb, sheet, style_section, rows = svc_row, cols = 1)
  svc <- service_rollup(pkg_coverage, roster)
  svc_table_row <- svc_row + 1
  openxlsx::writeDataTable(wb, sheet, svc, startRow = svc_table_row, tableStyle = "TableStyleMedium2")
  openxlsx::addStyle(wb, sheet, style_header, rows = svc_table_row, cols = seq_along(svc), gridExpand = TRUE)
  if (nrow(svc) > 0) {
    openxlsx::conditionalFormatting(
      wb, sheet, cols = which(names(svc) == "Number scored"),
      rows = (svc_table_row + 1):(svc_table_row + nrow(svc)),
      type = "colourScale", style = c(BPTAP$gap_bg, BPTAP$pct_mid, BPTAP$scored_bg)
    )
  }

  ## 3. the to-do list -- only what's NOT scored, one block per reviewer so
  ## each person's outstanding work is its own table
  section_row <- svc_table_row + nrow(svc) + 3
  openxlsx::writeData(wb, sheet, "Not yet scored, by reviewer", startCol = 1, startRow = section_row)
  openxlsx::addStyle(wb, sheet, style_section, rows = section_row, cols = 1)

  gaps_by_reviewer <- service_gaps_by_reviewer(pkg_coverage)
  row_cursor <- section_row + 1
  for (rv in names(gaps_by_reviewer)) {
    tbl <- gaps_by_reviewer[[rv]]
    openxlsx::writeData(wb, sheet, sprintf("%s -- %d not scored", rv, nrow(tbl)), startCol = 1, startRow = row_cursor)
    openxlsx::addStyle(wb, sheet, style_section, rows = row_cursor, cols = 1)
    table_row <- row_cursor + 1
    openxlsx::writeDataTable(wb, sheet, tbl, startRow = table_row, tableStyle = "TableStyleMedium2")
    openxlsx::addStyle(wb, sheet, style_header, rows = table_row, cols = seq_along(tbl), gridExpand = TRUE)
    row_cursor <- table_row + nrow(tbl) + 2
  }

  openxlsx::setColWidths(wb, sheet, cols = 1:3, widths = 30)
}

write_overview_sheet <- function(wb, coverage, roster, pkg_order) {
  openxlsx::addWorksheet(wb, "Overview")
  openxlsx::writeData(wb, "Overview", CONFIG$report_title, startCol = 1, startRow = 1)
  openxlsx::addStyle(wb, "Overview", style_title, rows = 1, cols = 1)
  n_services <- dplyr::n_distinct(coverage$reference, coverage$service)
  openxlsx::writeData(wb, "Overview", sprintf("As of %s -- %d reviewers, %d services across %d packages",
                                              format(CONFIG$report_date, "%d %B %Y"),
                                              length(roster), n_services, length(pkg_order)),
                      startCol = 1, startRow = 2)

  openxlsx::writeData(wb, "Overview", "Coverage by reviewer, across all packages", startCol = 1, startRow = 4)
  openxlsx::addStyle(wb, "Overview", style_section, rows = 4, cols = 1)
  overall <- reviewer_summary(coverage, roster) %>%
    dplyr::transmute(Reviewer = reviewer, `Services scored` = services_scored,
                     `Services not scored` = services_not_scored, `% scored` = pct_scored)
  openxlsx::writeDataTable(wb, "Overview", overall, startRow = 5, tableStyle = "TableStyleMedium2")
  openxlsx::addStyle(wb, "Overview", style_pct, rows = 6:(5 + nrow(overall)), cols = 4)

  pkg_row <- 5 + nrow(overall) + 3
  openxlsx::writeData(wb, "Overview", "Services by package", startCol = 1, startRow = pkg_row)
  openxlsx::addStyle(wb, "Overview", style_section, rows = pkg_row, cols = 1)
  pkg_tbl <- coverage %>%
    dplyr::group_by(package) %>%
    dplyr::summarise(
      services = dplyr::n_distinct(reference, service),
      services_with_any_reviewer = dplyr::n_distinct(reference[scored], service[scored]),
      .groups = "drop"
    ) %>%
    dplyr::mutate(package = factor(package, levels = pkg_order)) %>%
    dplyr::arrange(package) %>%
    dplyr::transmute(Package = as.character(package), `Services` = services,
                     `Scored by >=1 reviewer` = services_with_any_reviewer,
                     `Not yet scored by anyone` = services - services_with_any_reviewer)
  openxlsx::writeDataTable(wb, "Overview", pkg_tbl, startRow = pkg_row + 1, tableStyle = "TableStyleMedium2")

  openxlsx::setColWidths(wb, "Overview", cols = 1, widths = 38)
  openxlsx::setColWidths(wb, "Overview", cols = 2:4, widths = 18)
}

build_workbook <- function(coverage, roster, pkg_order) {
  wb <- openxlsx::createWorkbook()
  write_overview_sheet(wb, coverage, roster, pkg_order)

  used_names <- "Overview"
  for (pkg in pkg_order) {
    sheet <- sheet_name_for(pkg, used_names)
    used_names <- c(used_names, sheet)
    write_package_sheet(wb, sheet, pkg, coverage %>% dplyr::filter(package == pkg), roster)
  }
  wb
}

######
##Render

evidence  <- load_evidence()
log       <- load_reviewer_log()
roster    <- reviewer_roster(log)
units     <- review_units(evidence, log)
coverage  <- build_coverage(units, log, roster)
pkg_order <- package_order(evidence)

wb <- build_workbook(coverage, roster, pkg_order)
xlsx_path <- file.path(CONFIG$output_dir, "Not_Scored_Report_Details.xlsx")
openxlsx::saveWorkbook(wb, xlsx_path, overwrite = TRUE)
message("Wrote ", xlsx_path)
