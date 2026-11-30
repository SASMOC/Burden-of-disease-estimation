# =============================================================================
# 06_service_classification.R
# Reads the intervention service-classification Google Sheet (one tab per
# disease area: Maternal, Renal, Cancer Screening, Mental, Hemato-oncology,
# Optical) and exposes the registered service-level case distribution (the
# "estimated target" column) for use in any disease/intervention script.
#
# Source this file directly in a script that needs it, e.g.:
#   source(file.path("R", "06_service_classification.R"))
# It is NOT sourced by master_cleaning.R since it hits the network and most
# scripts don't need it.
# =============================================================================

SERVICE_SHEET_ID <- "1wVW3n67MzshY34eOkYkcy41n5qQUAlar8KBhp30usBw"

# category alias (lowercase) -> exact tab name in the workbook
SERVICE_SHEET_TABS <- c(
  maternal          = "Maternal",
  renal             = "Renal",
  "cancer screening" = "Cancer Screening",
  cancer            = "Cancer Screening",
  mental            = "Mental",
  "hemato-oncology" = "Hemato-oncology",
  hemato            = "Hemato-oncology",
  oncology          = "Hemato-oncology",
  optical           = "Optical",
  program           = "Program",
  surgical          = "Surgical"
)

#' Download the full classification workbook (all tabs) to a local temp file
#'
#' R's built-in connection handling (and download.file(method = "curl"))
#' can fail to resolve Google's host in some environments even though a
#' plain shell `curl -sL` succeeds - shell out directly.
.download_service_workbook <- function(sheet_id = SERVICE_SHEET_ID) {
  url <- sprintf("https://docs.google.com/spreadsheets/d/%s/export?format=xlsx", sheet_id)
  tmp <- tempfile(fileext = ".xlsx")
  status <- system2("curl", c("-sL", "-o", tmp, shQuote(url)))
  if (status != 0 || !file.exists(tmp) || file.size(tmp) == 0) {
    stop("Failed to download service classification workbook from: ", url)
  }
  tmp
}

#' Find the actual column name in `d` matching a pattern, robust to header
#' renames across tabs/over time (e.g. "Intervention Name" vs "Intervention",
#' "Service" vs "service"). Errors loudly if 0 or >1 columns match, rather
#' than silently picking the wrong one.
.find_col <- function(d, pattern, tab_name) {
  hits <- names(d)[grepl(pattern, names(d), ignore.case = TRUE)]
  if (length(hits) == 0) {
    stop("Tab '", tab_name, "': no column matching /", pattern, "/i. ",
         "Columns present: ", paste(names(d), collapse = ", "))
  }
  if (length(hits) > 1) {
    stop("Tab '", tab_name, "': multiple columns match /", pattern, "/i: ",
         paste(hits, collapse = ", "))
  }
  hits
}

.clean_classification_tab <- function(d, tab_name) {
  ref_col     <- .find_col(d, "^ref\\s*no", tab_name)
  interv_col  <- .find_col(d, "^intervention", tab_name)
  service_col <- .find_col(d, "^service", tab_name)
  icd_col     <- .find_col(d, "icd.?codes", tab_name)
  target_col  <- .find_col(d, "estimated.?target", tab_name)

  d %>%
    dplyr::select(dplyr::all_of(c(ref_col, interv_col, service_col, icd_col, target_col))) %>%
    rlang::set_names(c("ref_no", "intervention_name", "service", "icd_codes", "estimated_target")) %>%
    dplyr::mutate(dplyr::across(c(ref_no, intervention_name),
                                ~ dplyr::na_if(trimws(as.character(.x)), ""))) %>%
    tidyr::fill(ref_no, intervention_name, .direction = "down") %>%
    dplyr::filter(!is.na(service) & service != "") %>%
    dplyr::mutate(
      target_pct = as.numeric(stringr::str_extract(estimated_target, "^[0-9.]+")),
      target_text = trimws(as.character(estimated_target)),
      category = tab_name
    ) %>%
    dplyr::select(category, ref_no, intervention_name, service, icd_codes,
                  target_pct, target_text)
}

#' Resolve a category string (e.g. "maternal", "renal") to its exact tab name
resolve_service_tab <- function(category) {
  key <- tolower(trimws(category))
  if (!key %in% names(SERVICE_SHEET_TABS)) {
    stop("Unknown category '", category, "'. Known: ",
         paste(unique(SERVICE_SHEET_TABS), collapse = ", "))
  }
  unname(SERVICE_SHEET_TABS[key])
}

#' Load the classification sheet for ONE disease-area tab
#'
#' @param category one of "maternal", "renal", "cancer screening", "mental",
#'   "hemato-oncology", "optical" (case-insensitive), OR
#' @param tab the exact sheet/tab name, if you'd rather bypass the alias map
#' @return tibble: category, ref_no, intervention_name, service, icd_codes,
#'   target_pct (numeric, NA if not registered), target_text (raw string)
load_service_classification <- function(category = "maternal", tab = NULL) {
  tab_name <- if (!is.null(tab)) tab else resolve_service_tab(category)
  wb_path <- .download_service_workbook()
  d <- readxl::read_excel(wb_path, sheet = tab_name, col_types = "text")
  .clean_classification_tab(d, tab_name)
}

#' Load and combine EVERY tab in the classification workbook
#'
#' @return tibble as load_service_classification(), with `category` set to
#'   each tab's own name, stacked across all tabs, through to the end of
#'   every tab (not a sample).
load_all_service_classification <- function() {
  wb_path <- .download_service_workbook()
  tab_names <- readxl::excel_sheets(wb_path)
  purrr::map_dfr(tab_names, function(tab_name) {
    d <- readxl::read_excel(wb_path, sheet = tab_name, col_types = "text")
    if (nrow(d) == 0) return(NULL)
    .clean_classification_tab(d, tab_name)
  })
}

#' Distinct intervention codes + names, one row per intervention
#'
#' @param classification output of load_service_classification() /
#'   load_all_service_classification()
list_interventions <- function(classification) {
  classification %>%
    dplyr::distinct(category, ref_no, intervention_name) %>%
    dplyr::filter(!is.na(ref_no))
}

#' Get the registered service rows for one intervention
#'
#' @param classification output of load_service_classification()
#' @param ref_no intervention reference number, e.g. "INTERV-NRFH-2026-04-0006"
get_service_distribution <- function(classification, ref_no) {
  classification %>%
    dplyr::filter(.data$ref_no == !!ref_no) %>%
    dplyr::select(service, target_pct, target_text)
}

#' Apply the registered percentages to a total case count
#'
#' Rows with no registered target_pct (blank in the sheet) are returned with
#' estimated_cases = NA rather than 0, since blank means "not registered",
#' not "zero".
#'
#' @param total_cases numeric scalar - the case total the percentages apply to
#' @param classification output of load_service_classification()
#' @param ref_no intervention reference number
apply_registered_distribution <- function(total_cases, classification, ref_no) {
  get_service_distribution(classification, ref_no) %>%
    dplyr::mutate(
      total_cases = total_cases,
      estimated_cases = ifelse(is.na(target_pct), NA_real_,
                               round(total_cases * target_pct / 100, 0))
    )
}
