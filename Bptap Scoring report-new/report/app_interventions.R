## BPTAP Weighted Scoring Report
## Reads the cleaned panel scores and the criteria weights, averages every
## service's scores per criterion, folds mortality + morbidity into one
## Burden of Disease (BoD) figure, applies the 12 criteria weights, and
## writes a ranked workbook -- one cross-package ranking tab, one tab per
## package, a "Data used" tab holding an untouched copy of the cleaned
## scores, and a "Weights" tab holding an untouched copy of the weights.

## Anchor to this script's own folder so app.R behaves the same no matter
## where it's launched from -- config.R and the relative paths inside it
## are only correct when the working directory is "report" (there's a
## second, unrelated config.R one level up, in the project root).
this_file_dir <- (function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_flag <- "--file="
  match <- grep(file_flag, args)
  if (length(match) > 0) {
    # Rscript mangles spaces in the script path to "~+~" in --file= and
    # never decodes them back (a long-standing quirk on macOS) -- undo it
    # before treating this as a real path
    file_path <- gsub("~+~", " ", sub(file_flag, "", args[match]), fixed = TRUE)
    return(dirname(normalizePath(file_path)))
  }
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    ctx_path <- rstudioapi::getActiveDocumentContext()$path
    if (nzchar(ctx_path)) return(dirname(normalizePath(ctx_path)))
  }
  getwd()
})()
setwd(this_file_dir)

source("config.R")

#######
## Palette -- same family as the original BPTAP scoring report, kept here
## so this workbook reads as part of the same reporting suite
BPTAP <- list(
  navy      = "#0E3A53",
  teal      = "#1B8A8A",
  paper     = "#F4F6F5",
  line      = "#D7DEDD",
  scale_lo  = "#F8696B",
  scale_mid = "#FFEB84",
  scale_hi  = "#63BE7B"
)

style_title   <- openxlsx::createStyle(fontSize = 16, textDecoration = "bold", fontColour = BPTAP$navy)
style_section <- openxlsx::createStyle(fontSize = 12, textDecoration = "bold", fontColour = BPTAP$navy)
style_header  <- openxlsx::createStyle(
  fontColour = "#FFFFFF", fgFill = BPTAP$navy, textDecoration = "bold",
  halign = "center", valign = "center", wrapText = TRUE, border = "TopBottom"
)

#######
## Criteria
## The cleaned scores file has 13 raw criterion columns (mortality and
## morbidity scored separately). The weights file has 12, because it
## scores Burden of Disease as a single combined figure -- so mortality
## and morbidity are averaged together into `bod` before any weight is
## ever applied. Order here matches the weights file, so a weight always
## lines up with the criterion it belongs to.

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

# final 12 criteria (after the BoD merge), internal name -> workbook label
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

#######
## Load data
## Two copies of each source file are kept: an untouched one (original
## column names, nothing filtered) for the "Data used" tab, and a working
## copy (clean column names, blank-package rows dropped) that the scoring
## functions below actually use.

load_cleaned_scores_original <- function(path = CONFIG$cleaned_scores_file) {
  readxl::read_excel(path, sheet = "Sheet1")
}

## Rows with no package assigned aren't a real package to rank, so they're
## dropped here rather than carried through as an "Unspecified" tab.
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
## Step 1 + 2: average per criterion, then fold in Burden of Disease
## One row per service. Each of the 13 raw criteria is the mean of that
## criterion's non-blank reviewer scores -- a reviewer who left one
## criterion blank only drops out of that criterion's average, never out
## of the whole service, and a blank never counts as a 0. `reviewers` is
## the count of distinct reviewers who scored the service at all, so the
## number of scorers behind any one criterion's average adjusts on its
## own as blanks come and go.
# average_scores_by_service <- function(cleaned_scores) {
#   cleaned_scores |>
#     dplyr::group_by(package, reference, intervention, service) |>
#     dplyr::summarise(
#       reviewers = dplyr::n_distinct(reviewer),
#       dplyr::across(dplyr::all_of(raw_criteria_columns), ~ round(mean(.x, na.rm = TRUE), 2)),
#       .groups = "drop"
#     ) |>
#     # mean() of an all-blank criterion returns NaN, not NA -- put that back
#     # to a normal missing value so it behaves like every other blank cell
#     dplyr::mutate(dplyr::across(dplyr::all_of(raw_criteria_columns), ~ ifelse(is.nan(.x), NA_real_, .x)))
# }
average_scores_by_intervention <- function(cleaned_scores) {
  cleaned_scores |>
    dplyr::group_by(package, reference, intervention, service) |>
    dplyr::summarise(
      reviewers = dplyr::n_distinct(reviewer),
      dplyr::across(dplyr::all_of(raw_criteria_columns), ~ round(mean(.x, na.rm = TRUE), 2)),
      .groups = "drop"
    ) |>
    # mean() of an all-blank criterion returns NaN, not NA -- put that back
    # to a normal missing value so it behaves like every other blank cell
    dplyr::mutate(dplyr::across(dplyr::all_of(raw_criteria_columns), ~ ifelse(is.nan(.x), NA_real_, .x)))
}

## Burden of Disease is reported as one figure, not two: its average score
## is the average of the morbidity average and the mortality average
## computed above. This is the "average scores" table used everywhere
## downstream -- 12 criteria, in the same order as the weights file.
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
## Step 3: apply weights, then total and percentage
## Each of the 12 average scores is multiplied by its own criterion
## weight. The weights sum to exactly 1, and every score maxes out at 5,
## so the weighted total also maxes out at 5 -- percentage is simply the
## total measured against that 5-point ceiling.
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

## Ranks services highest total first. Reused both for the cross-package
## Ranking tab (every scored service) and for each package tab (that
## package's services only, ranked 1..n on their own). Always call this on
## a `meets_threshold()` subset -- a rank is only meaningful once the
## low-reviewer services have already been set aside.
rank_services <- function(weighted_scores) {
  weighted_scores |>
    dplyr::arrange(dplyr::desc(total)) |>
    dplyr::mutate(rank = dplyr::row_number()) |>
    dplyr::transmute(
      reference, intervention, service, package, reviewers,
      total, rank, percentage
    )
}

## A service scored by fewer than `reviewer_threshold` reviewers isn't a
## reliable basis for a rank, so it's set aside instead of ranked -- see
## `meets_threshold()` / `below_threshold()` below.
reviewer_threshold <- 5

meets_threshold <- function(weighted_scores) {
  dplyr::filter(weighted_scores, reviewers >= reviewer_threshold)
}

below_threshold <- function(weighted_scores) {
  dplyr::filter(weighted_scores, reviewers < reviewer_threshold)
}

#######
## Excel output

# Excel sheet names cap out at 31 characters and reject : \ / ? * [ ] --
# trim to the last whole word inside that limit instead of chopping
# mid-word, and disambiguate on collision
sheet_name_for <- function(package_name, used_names) {
  name <- stringr::str_squish(package_name)
  name <- stringr::str_replace_all(name, "[:\\\\/?*\\[\\]]", "-")
  if (nchar(name) > 31) {
    name <- substr(name, 1, 31)
    name <- stringr::str_replace(name, "\\s+\\S*$", "")
  }
  name <- substr(stringr::str_squish(name), 1, 31)
  original_name <- name
  suffix_number <- 2
  while (name %in% used_names) {
    suffix <- paste0(" ", suffix_number)
    name <- paste0(substr(original_name, 1, 31 - nchar(suffix)), suffix)
    suffix_number <- suffix_number + 1
  }
  name
}

ranking_display <- function(ranking) {
  ranking |>
    dplyr::transmute(
      Reference = reference,
      Intervention = intervention,
      Service = service,
      Package = package,
      Reviewers = reviewers,
      Total = total,
      Rank = rank,
      Percentage = percentage
    )
}

## Same shape as ranking_display(), minus Rank -- these services were set
## aside before ranking, so they never get a rank number.
below_threshold_display <- function(weighted_scores) {
  weighted_scores |>
    dplyr::transmute(
      Reference = reference,
      Intervention = intervention,
      Service = service,
      Package = package,
      Reviewers = reviewers,
      Total = total,
      Percentage = percentage
    )
}

average_scores_display <- function(average_scores_bod) {
  average_scores_bod |>
    dplyr::rename(!!!setNames(names(criteria_labels), criteria_labels)) |>
    dplyr::transmute(
      Reference = reference,
      Intervention = intervention,
      Service = service,
      Reviewers = reviewers,
      dplyr::across(dplyr::all_of(unname(criteria_labels)))
    )
}

weighted_scores_display <- function(weighted_scores) {
  weighted_scores |>
    dplyr::rename(!!!setNames(names(criteria_labels), criteria_labels)) |>
    dplyr::transmute(
      Reference = reference,
      Intervention = intervention,
      Service = service,
      Reviewers = reviewers,
      dplyr::across(dplyr::all_of(unname(criteria_labels))),
      Total = total,
      Percentage = percentage
    )
}

## `color_columns` get the usual low-red / mid-yellow / high-green scale.
## `reverse_color_columns` get it flipped -- low-green / high-red -- which
## is what a Rank column needs, since rank 1 (the best) is the *lowest*
## number.
write_table_section <- function(wb, sheet, title, table, start_row,
                                 color_columns = intersect(names(table), c(unname(criteria_labels), "Total", "Percentage")),
                                 reverse_color_columns = character(0)) {
  openxlsx::writeData(wb, sheet, title, startCol = 1, startRow = start_row)
  openxlsx::addStyle(wb, sheet, style_section, rows = start_row, cols = 1)

  table_row <- start_row + 1
  openxlsx::writeDataTable(wb, sheet, table, startRow = table_row, tableStyle = "TableStyleMedium2")
  openxlsx::addStyle(wb, sheet, style_header, rows = table_row, cols = seq_along(table), gridExpand = TRUE)

  if (nrow(table) > 0) {
    color_cols <- which(names(table) %in% color_columns)
    if (length(color_cols) > 0) {
      openxlsx::conditionalFormatting(
        wb, sheet, cols = color_cols, rows = (table_row + 1):(table_row + nrow(table)),
        type = "colourScale", style = c(BPTAP$scale_lo, BPTAP$scale_mid, BPTAP$scale_hi)
      )
    }
    reverse_color_cols <- which(names(table) %in% reverse_color_columns)
    if (length(reverse_color_cols) > 0) {
      openxlsx::conditionalFormatting(
        wb, sheet, cols = reverse_color_cols, rows = (table_row + 1):(table_row + nrow(table)),
        type = "colourScale", style = c(BPTAP$scale_hi, BPTAP$scale_mid, BPTAP$scale_lo)
      )
    }
  }
  openxlsx::setColWidths(wb, sheet, cols = 1:ncol(table), widths = 16)
  openxlsx::setColWidths(wb, sheet, cols = which(names(table) %in% c("Reference", "Intervention", "Service", "Package")), widths = 30)

  # next section starts three rows below this table's last row
  table_row + nrow(table) + 3
}

## Ranking tables get their own colouring rules, distinct from the default:
## Total keeps the usual scale, Percentage gets none, and Rank gets a
## green-to-red scale with rank 1 (best) at the green end.
write_ranking_table_section <- function(wb, sheet, title, table, start_row) {
  write_table_section(wb, sheet, title, table, start_row,
                       color_columns = "Total", reverse_color_columns = "Rank")
}

write_ranking_sheet <- function(wb, ranking) {
  openxlsx::addWorksheet(wb, "Ranking")
  openxlsx::writeData(wb, "Ranking", "Ranking of interventions", startCol = 1, startRow = 1)
  openxlsx::addStyle(wb, "Ranking", style_title, rows = 1, cols = 1)

  write_ranking_table_section(wb, "Ranking", "Ranking", ranking_display(ranking), start_row = 3)
  openxlsx::freezePane(wb, "Ranking", firstActiveRow = 5, firstActiveCol = 2)
}

write_package_sheet <- function(wb, sheet, package_name, package_average_scores, package_weighted_scores) {
  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(wb, sheet, package_name, startCol = 1, startRow = 1)
  openxlsx::addStyle(wb, sheet, style_title, rows = 1, cols = 1)

  package_ranked  <- rank_services(meets_threshold(package_weighted_scores))
  package_below   <- below_threshold(package_weighted_scores)

  next_row <- write_ranking_table_section(wb, sheet, "Ranking within package", ranking_display(package_ranked), start_row = 3)
  next_row <- write_table_section(wb, sheet, "Doesn't meet threshold", below_threshold_display(package_below), start_row = next_row)
  next_row <- write_table_section(wb, sheet, "Average scores", average_scores_display(package_average_scores), start_row = next_row)
  write_table_section(wb, sheet, "Weighted scores", weighted_scores_display(package_weighted_scores), start_row = next_row)
}

write_cleaned_scores_sheet <- function(wb, cleaned_scores_original) {
  openxlsx::addWorksheet(wb, "Data used")
  openxlsx::writeDataTable(wb, "Data used", cleaned_scores_original, startRow = 1, tableStyle = "TableStyleMedium2")
}

write_weights_sheet <- function(wb, criteria_weights_original) {
  openxlsx::addWorksheet(wb, "Weights")
  openxlsx::writeDataTable(wb, "Weights", criteria_weights_original, startRow = 1, tableStyle = "TableStyleMedium2")
}

build_workbook <- function(ranking, average_scores_bod, weighted_scores, cleaned_scores_original, criteria_weights_original) {
  wb <- openxlsx::createWorkbook()
  write_ranking_sheet(wb, ranking)

  packages <- sort(unique(weighted_scores$package))
  used_sheet_names <- c("Ranking", "Data used", "Weights")
  for (package_name in packages) {
    sheet <- sheet_name_for(package_name, used_sheet_names)
    used_sheet_names <- c(used_sheet_names, sheet)
    write_package_sheet(
      wb, sheet, package_name,
      dplyr::filter(average_scores_bod, package == package_name),
      dplyr::filter(weighted_scores, package == package_name)
    )
  }

  write_cleaned_scores_sheet(wb, cleaned_scores_original)
  write_weights_sheet(wb, criteria_weights_original)
  wb
}

#######
## Render

cleaned_scores_original  <- load_cleaned_scores_original()
cleaned_scores           <- load_cleaned_scores(cleaned_scores_original)
criteria_weights_original <- load_criteria_weights_original()
criteria_weights          <- load_criteria_weights(criteria_weights_original)

average_scores      <- average_scores_by_intervention(cleaned_scores)
average_scores_bod   <- combine_burden_of_disease(average_scores)
weighted_scores      <- apply_criteria_weights(average_scores_bod, criteria_weights)
ranking              <- rank_services(meets_threshold(weighted_scores))

workbook  <- build_workbook(ranking, average_scores_bod, weighted_scores, cleaned_scores_original, criteria_weights_original)
xlsx_path <- file.path(CONFIG$output_dir, "BPTAP_Weighted_Scoring_Report.xlsx")
openxlsx::saveWorkbook(workbook, xlsx_path, overwrite = TRUE)
message("Wrote ", xlsx_path)
