## Shared scoring + Excel-writing functions behind every "<package> ranking"
## report (renal_ranking.R, hematology_ranking.R, ...) and final_ranking.R,
## which combines all of them into one cross-package ranking.
##
## What every one of those reports has in common:
##   - average every service's scores per criterion, fold mortality +
##     morbidity into one Burden of Disease (BoD) figure, apply the 12
##     criteria weights, rank by total (same approach as app.R)
##   - some interventions get COMBINED first: every service under that
##     intervention is averaged into a single row, labelled by the
##     intervention name (not any one service name)
##   - some are left SEPARATE: every service its own row, no averaging
##   - some are REMOVED entirely: excluded from the ranking, shown in a
##     "Removed (not ranked)" table instead (duplicate data entry,
##     superseded by another intervention, or below the reviewer threshold)
##
## Which references fall into which bucket, per package, lives in
## package_definitions.R -- not here. This file has no package-specific
## names or reference numbers in it.

#######
## Palette -- header band only, no colour-scale heatmaps. These reports are
## meant to be read top to bottom by a person, not scanned for colour.
BPTAP <- list(
  navy = "#0E3A53"
)

style_title   <- openxlsx::createStyle(fontSize = 16, textDecoration = "bold", fontColour = BPTAP$navy)
style_section <- openxlsx::createStyle(fontSize = 12, textDecoration = "bold", fontColour = BPTAP$navy)
style_header  <- openxlsx::createStyle(
  fontColour = "#FFFFFF", fgFill = BPTAP$navy, textDecoration = "bold",
  halign = "center", valign = "center", wrapText = TRUE, border = "TopBottom"
)

#######
## Criteria -- identical to app.R's, so the same weights file drives every
## report the same way.
raw_criteria_columns <- c(
  "clinical_effectiveness",
  "safety",
  "quality",
  "burden_of_disease_morbidity",
  "burden_of_disease_mortality",
  "incidence_or_occurrence_of_diseases",
  "equity",
  "cost_effectiveness",
  "budgetary_impact_and_affordability_of_intervention",
  "feasibility_of_implementation_of_the_intervention",
  "catastrophic_health_expenditure",
  "access_to_healthcare",
  "congruence_with_existing_priorities_in_the_health_sector"
)

criteria_labels <- c(
  clinical_effectiveness   = "Clinical effectiveness",
  safety                   = "Safety",
  quality                  = "Quality",
  bod                      = "BoD",
  incidence                = "Incidence",
  equity                   = "Equity",
  cost_effectiveness       = "Cost-effectiveness",
  budget_impact            = "Budget impact",
  feasibility              = "Feasibility",
  catastrophic_expenditure = "Catastrophic expenditure",
  access_to_healthcare     = "Access to healthcare",
  congruence_w_priorities  = "Congruence w/ priorities"
)
criteria_columns <- names(criteria_labels)

## A service scored by fewer than this many reviewers isn't a reliable
## basis for a rank -- set aside into the Removed table instead (same
## threshold app.R uses).
reviewer_threshold <- 5

#######
## Load data
## Two copies of the cleaned scores: an untouched one (original column
## names, every package) for the "data used" tabs, and a working copy
## (clean names, blank-package rows dropped) for scoring.

load_cleaned_scores_original <- function(path = CONFIG$cleaned_scores_file) {
  readxl::read_excel(path, sheet = "Sheet1")
}

load_cleaned_scores <- function(cleaned_scores_original) {
  cleaned_scores_original |>
    janitor::clean_names() |>
    dplyr::filter(!is.na(package), package != "") |>
    dplyr::mutate(dplyr::across(c(reference, intervention, service, package, reviewer), stringr::str_squish))
}

load_criteria_weights_original <- function(path = CONFIG$criteria_weights_file) {
  readxl::read_excel(path, sheet = "Sheet1")
}

load_criteria_weights <- function(criteria_weights_original) {
  criteria_weights_original |>
    janitor::clean_names() |>
    dplyr::rename(bod = bo_d)
}

#######
## Step 1: average per criterion -- two grouping levels
## `by_service` keeps every service as its own row -- used for `separate`
## interventions.
## `by_intervention` drops `service` from the grouping entirely, so every
## reviewer score across every service under that intervention lands in one
## average -- this is what `combined` interventions are ranked on, and the
## resulting row is labelled by the intervention name (there is no longer
## one single "service" underneath it).
average_scores_by_service <- function(cleaned_scores) {
  cleaned_scores |>
    dplyr::group_by(package, reference, intervention, service) |>
    dplyr::summarise(
      reviewers = dplyr::n_distinct(reviewer),
      dplyr::across(dplyr::all_of(raw_criteria_columns), ~ round(mean(.x, na.rm = TRUE), 2)),
      .groups = "drop"
    ) |>
    dplyr::mutate(dplyr::across(dplyr::all_of(raw_criteria_columns), ~ ifelse(is.nan(.x), NA_real_, .x)))
}

## The combined row's "service" isn't the intervention name -- it's every
## QUALIFYING service that went into the average, joined with "/", in the
## order they first appear in the data (e.g. "Uncomplicated SVD
## Singleton/Uncomplicated SVD Induction of Labour/..."). A service that
## doesn't meet the reviewer threshold on its own is left out of that name
## -- it still counts toward the combined row's average and `reviewers`
## count below (this only changes what's displayed, not what's averaged).
## If NO service in the group meets the threshold, the name falls back to
## the intervention name rather than showing blank.
## Applies everywhere this function is used: whole-reference `combined`, a
## `partial` reference's combined subset, and an explicitly `removed`
## reference's (unranked, display-only) average.
average_scores_by_intervention <- function(cleaned_scores) {
  qualifying_service_names <- cleaned_scores |>
    dplyr::distinct(package, reference, intervention, service) |>
    dplyr::left_join(
      cleaned_scores |>
        dplyr::group_by(package, reference, intervention, service) |>
        dplyr::summarise(service_reviewers = dplyr::n_distinct(reviewer), .groups = "drop"),
      by = c("package", "reference", "intervention", "service")
    ) |>
    dplyr::filter(service_reviewers >= reviewer_threshold) |>
    dplyr::group_by(package, reference, intervention) |>
    dplyr::summarise(service = paste(service, collapse = "/"), .groups = "drop")

  cleaned_scores |>
    dplyr::group_by(package, reference, intervention) |>
    dplyr::summarise(
      reviewers = dplyr::n_distinct(reviewer),
      dplyr::across(dplyr::all_of(raw_criteria_columns), ~ round(mean(.x, na.rm = TRUE), 2)),
      .groups = "drop"
    ) |>
    dplyr::mutate(dplyr::across(dplyr::all_of(raw_criteria_columns), ~ ifelse(is.nan(.x), NA_real_, .x))) |>
    dplyr::left_join(qualifying_service_names, by = c("package", "reference", "intervention")) |>
    dplyr::mutate(service = dplyr::if_else(is.na(service) | service == "", intervention, service))
}

## Burden of Disease folded into one figure -- same shape as app.R's table,
## 12 criteria in weights-file order.
combine_burden_of_disease <- function(average_scores) {
  average_scores |>
    dplyr::mutate(bod = round((burden_of_disease_morbidity + burden_of_disease_mortality) / 2, 2)) |>
    dplyr::select(
      package, reference, intervention, service, reviewers,
      clinical_effectiveness, safety, quality, bod,
      incidence = incidence_or_occurrence_of_diseases,
      equity, cost_effectiveness,
      budget_impact = budgetary_impact_and_affordability_of_intervention,
      feasibility = feasibility_of_implementation_of_the_intervention,
      catastrophic_expenditure = catastrophic_health_expenditure,
      access_to_healthcare,
      congruence_w_priorities = congruence_with_existing_priorities_in_the_health_sector
    )
}

#######
## Step 2: apply weights, then total and percentage -- identical to app.R
apply_criteria_weights <- function(average_scores_bod, criteria_weights) {
  weight_lookup <- as.list(criteria_weights[1, criteria_columns])

  average_scores_bod |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(criteria_columns),
        ~ round(.x * weight_lookup[[dplyr::cur_column()]], 4)
      )
    ) |>
    dplyr::mutate(
      total      = round(rowSums(dplyr::across(dplyr::all_of(criteria_columns)), na.rm = TRUE), 4),
      percentage = round(total / 5 * 100, 2)
    )
}

rank_rows <- function(weighted_scores) {
  weighted_scores |>
    dplyr::arrange(dplyr::desc(total)) |>
    dplyr::mutate(rank = dplyr::row_number()) |>
    dplyr::transmute(reference, intervention, service, package, reviewers, total, rank, percentage)
}

meets_threshold <- function(weighted_scores) dplyr::filter(weighted_scores, reviewers >= reviewer_threshold)
below_threshold <- function(weighted_scores) dplyr::filter(weighted_scores, reviewers < reviewer_threshold)

ranking_display <- function(ranking) {
  ranking |>
    dplyr::transmute(
      Reference = reference, Intervention = intervention, Service = service,
      Package = package, Reviewers = reviewers, Total = total, Rank = rank, Percentage = percentage
    )
}

## Same columns as the ranking display, minus Rank, plus a Reason column --
## this is the shape the Removed table uses for everything that doesn't get
## ranked, whichever bucket it came from.
removed_display <- function(weighted_scores, reason) {
  weighted_scores |>
    dplyr::transmute(
      Reference = reference, Intervention = intervention, Service = service,
      Package = package, Reviewers = reviewers, Total = total, Percentage = percentage,
      Reason = reason
    )
}

## Pre-weight average per criterion, one row per ranked row (combined
## intervention rows and separate service rows alike) -- all 12 criteria,
## before any weight is applied.
average_scores_display <- function(average_scores_bod) {
  average_scores_bod |>
    dplyr::rename(!!!setNames(names(criteria_labels), criteria_labels)) |>
    dplyr::transmute(
      Reference = reference, Intervention = intervention, Service = service,
      Reviewers = reviewers, dplyr::across(dplyr::all_of(unname(criteria_labels)))
    )
}

## Same rows, after each criterion has been multiplied by its weight, plus
## Total and Percentage.
weighted_scores_display <- function(weighted_scores) {
  weighted_scores |>
    dplyr::rename(!!!setNames(names(criteria_labels), criteria_labels)) |>
    dplyr::transmute(
      Reference = reference, Intervention = intervention, Service = service,
      Reviewers = reviewers, dplyr::across(dplyr::all_of(unname(criteria_labels))),
      Total = total, Percentage = percentage
    )
}

#######
## Classification + per-package scoring
## These two functions are what a package-specific script (or
## final_ranking.R, looping over every package) actually calls.

## Every reference in `pkg_references` must appear in exactly one of
## `package_def$combined` / `$separate` / `$partial` (its names) /
## `$removed$reference` -- stops rather than silently guessing when a new
## reference shows up in a data refresh, and warns (doesn't stop) about a
## classified reference that's disappeared from the data, since that's safe
## to ignore or clean up later. `$partial` is optional -- most packages
## don't need it, so a package_def without it is treated as `list()`.
check_classification <- function(pkg_references, package_def, script_label) {
  classified <- c(package_def$combined, package_def$separate, names(package_def$partial), package_def$removed$reference)

  unclassified <- setdiff(pkg_references, classified)
  if (length(unclassified) > 0) {
    stop(
      script_label, ": intervention reference(s) in the ", package_def$package_name,
      " package aren't classified yet as combined / separate / partial / removed -- add them to ",
      "package_definitions.R before re-running: ", paste(unclassified, collapse = ", ")
    )
  }
  stale <- setdiff(classified, pkg_references)
  if (length(stale) > 0) {
    warning(
      script_label, ": classified reference(s) no longer found in the ", package_def$package_name,
      " package data (safe to remove from package_definitions.R): ", paste(stale, collapse = ", ")
    )
  }
  invisible(NULL)
}

## For each reference in `package_def$partial` (a named list, reference ->
## vector of service names), checks that every named service actually
## exists under that reference in the data -- catches a typo'd service name
## (wrong case, extra space, ...) that would otherwise just silently leave
## that service out of the combined row and in the "separate" leftovers
## instead, with no error.
check_partial_services <- function(pkg_scores, package_def, script_label) {
  for (ref in names(package_def$partial)) {
    actual_services <- unique(pkg_scores$service[pkg_scores$reference == ref])
    missing <- setdiff(unlist(package_def$partial[[ref]], use.names = FALSE), actual_services)
    if (length(missing) > 0) {
      stop(
        script_label, ": service name(s) listed under ", ref, " in package_definitions.R's `partial` ",
        "don't match any service in the data for that reference (check spelling/casing): ",
        paste(missing, collapse = ", ")
      )
    }
  }
  invisible(NULL)
}

## Builds one package's combined+separate+partial average-scores table
## (pre-weight) plus its explicitly-removed rows (scored, for the Removed
## table, but never ranked). Deliberately doesn't rank -- call
## rank_and_finalize() on the result, either alone (a single-package report)
## or bound together with other packages' `average_scores_bod` first (a
## cross-package one).
build_package_scores <- function(cleaned_scores, cleaned_scores_original, criteria_weights, package_def, script_label) {
  pkg_scores          <- dplyr::filter(cleaned_scores, package == package_def$package_name)
  pkg_scores_original <- dplyr::filter(cleaned_scores_original, package == package_def$package_name)

  check_classification(unique(pkg_scores$reference), package_def, script_label)
  check_partial_services(pkg_scores, package_def, script_label)

  combined_scores <- average_scores_by_intervention(dplyr::filter(pkg_scores, reference %in% package_def$combined))
  separate_scores <- average_scores_by_service(dplyr::filter(pkg_scores, reference %in% package_def$separate))

  ## `partial` references contribute TWO kinds of rows: the named services
  ## averaged into one row (labelled by the intervention name, same as
  ## `combined`), and every other service under that same reference kept
  ## individual (same as `separate`) -- whatever's left over is worked out
  ## from the data itself, not listed a second time in package_definitions.R.
  ##
  ## `package_def$partial[[ref]]` is either a plain character vector (one
  ## combined subgroup, labelled by the intervention name -- the original,
  ## still-supported form) or a named list of character vectors (several
  ## combined subgroups from the SAME reference, each labelled by its own
  ## name instead of the intervention name, e.g. list("Insert catheter" =
  ## c(...), "Removal" = c(...))). Either way, every service not named
  ## under `ref` falls to that reference's separate leftover rows.
  partial_refs <- names(package_def$partial)
  if (length(partial_refs) > 0) {
    partial_combined_scores <- dplyr::bind_rows(lapply(partial_refs, function(ref) {
      groups <- package_def$partial[[ref]]
      if (is.list(groups)) {
        dplyr::bind_rows(lapply(names(groups), function(group_label) {
          average_scores_by_intervention(dplyr::filter(pkg_scores, reference == ref, service %in% groups[[group_label]])) |>
            dplyr::mutate(service = group_label)
        }))
      } else {
        average_scores_by_intervention(dplyr::filter(pkg_scores, reference == ref, service %in% groups))
      }
    }))
    partial_separate_scores <- dplyr::bind_rows(lapply(partial_refs, function(ref) {
      named_services <- unlist(package_def$partial[[ref]], use.names = FALSE)
      average_scores_by_service(dplyr::filter(pkg_scores, reference == ref, !(service %in% named_services)))
    }))
  } else {
    partial_combined_scores <- average_scores_by_intervention(dplyr::filter(pkg_scores, reference %in% character(0)))
    partial_separate_scores <- average_scores_by_service(dplyr::filter(pkg_scores, reference %in% character(0)))
  }

  average_scores_bod <- dplyr::bind_rows(combined_scores, separate_scores, partial_combined_scores, partial_separate_scores) |>
    combine_burden_of_disease()

  removed_scores <- average_scores_by_intervention(dplyr::filter(pkg_scores, reference %in% package_def$removed$reference)) |>
    combine_burden_of_disease() |>
    apply_criteria_weights(criteria_weights) |>
    dplyr::left_join(package_def$removed, by = "reference")
  removed_rows <- removed_display(removed_scores, reason = removed_scores$reason)

  list(
    scores_original    = pkg_scores_original,
    average_scores_bod = average_scores_bod,
    removed_rows       = removed_rows
  )
}

## Applies weights to `average_scores_bod`, ranks the rows that meet the
## reviewer threshold, and folds any below-threshold rows into
## `removed_rows` (the explicitly-removed rows from build_package_scores())
## -- the shape every ranking sheet, single-package or cross-package, is
## built from.
rank_and_finalize <- function(average_scores_bod, removed_rows, criteria_weights) {
  weighted_scores <- apply_criteria_weights(average_scores_bod, criteria_weights)
  ranking <- rank_rows(meets_threshold(weighted_scores))

  below <- below_threshold(weighted_scores)
  below_rows <- removed_display(
    below, reason = paste0("Below reviewer threshold (", below$reviewers, " of ", reviewer_threshold, " required)")
  )

  list(
    weighted_scores = weighted_scores,
    ranking         = ranking,
    removed         = dplyr::bind_rows(removed_rows, below_rows)
  )
}

#######
## Excel output -- plain tables, no conditional-formatting colour scales,
## no frozen panes: meant to be read start to finish, not scanned.

write_plain_table_section <- function(wb, sheet, title, table, start_row) {
  openxlsx::writeData(wb, sheet, title, startCol = 1, startRow = start_row)
  openxlsx::addStyle(wb, sheet, style_section, rows = start_row, cols = 1)

  table_row <- start_row + 1
  openxlsx::writeDataTable(wb, sheet, table, startRow = table_row, tableStyle = "TableStyleLight1")
  openxlsx::addStyle(wb, sheet, style_header, rows = table_row, cols = seq_along(table), gridExpand = TRUE)

  openxlsx::setColWidths(wb, sheet, cols = 1:ncol(table), widths = 16)
  openxlsx::setColWidths(wb, sheet, cols = which(names(table) %in% c("Reference", "Intervention", "Service", "Package")), widths = 34)
  if ("Reason" %in% names(table)) openxlsx::setColWidths(wb, sheet, cols = which(names(table) == "Reason"), widths = 48)

  table_row + nrow(table) + 3
}

write_ranking_sheet <- function(wb, sheet_name, subtitle, ranking, removed) {
  openxlsx::addWorksheet(wb, sheet_name)
  openxlsx::writeData(wb, sheet_name, sheet_name, startCol = 1, startRow = 1)
  openxlsx::addStyle(wb, sheet_name, style_title, rows = 1, cols = 1)
  openxlsx::writeData(wb, sheet_name, subtitle, startCol = 1, startRow = 2)

  next_row <- write_plain_table_section(wb, sheet_name, "Ranking", ranking_display(ranking), start_row = 4)
  write_plain_table_section(wb, sheet_name, "Removed (not ranked)", removed, start_row = next_row)
  invisible(NULL)
}

write_weighted_scoring_sheet <- function(wb, sheet_name, subtitle, average_scores_bod, weighted_scores) {
  openxlsx::addWorksheet(wb, sheet_name)
  openxlsx::writeData(wb, sheet_name, sheet_name, startCol = 1, startRow = 1)
  openxlsx::addStyle(wb, sheet_name, style_title, rows = 1, cols = 1)
  openxlsx::writeData(wb, sheet_name, subtitle, startCol = 1, startRow = 2)

  next_row <- write_plain_table_section(wb, sheet_name, "Average scores", average_scores_display(average_scores_bod), start_row = 4)
  write_plain_table_section(wb, sheet_name, "Weighted scores", weighted_scores_display(weighted_scores), start_row = next_row)
  invisible(NULL)
}

write_cleaned_scores_sheet <- function(wb, sheet_name, scores_original) {
  openxlsx::addWorksheet(wb, sheet_name)
  openxlsx::writeDataTable(wb, sheet_name, scores_original, startRow = 1, tableStyle = "TableStyleLight1")
}

write_weights_sheet <- function(wb, criteria_weights_original) {
  openxlsx::addWorksheet(wb, "Weights")
  openxlsx::writeDataTable(wb, "Weights", criteria_weights_original, startRow = 1, tableStyle = "TableStyleLight1")
}
