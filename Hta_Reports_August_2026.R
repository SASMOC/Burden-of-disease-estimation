### HBTAP Evidence Synthesis Report
##Naivasha August 2026


library(googlesheets4); library(officer); library(flextable);library(xml2); library(dplyr); library(stringr); library(purrr); library(tidyr)

####
##Paths & config
####

BASE_DIR_RAW <- "~/Library/CloudStorage/Dropbox/Dropbox_October 2025/HBTAP/HTA_Reports_Output"
BASE_DIR <- tryCatch(
  normalizePath(BASE_DIR_RAW, winslash = "/", mustWork = TRUE),
  error = function(e) {
    stop(sprintf(
      "BASE_DIR does not exist: %s\nExpanded to: %s\nCheck the Dropbox path/name (spaces, folder renamed, not yet synced, etc.).",
      BASE_DIR_RAW, path.expand(BASE_DIR_RAW)
    ))
  }
)
setwd(BASE_DIR)
message("Working directory set to: ", BASE_DIR)

SHEET_URL <- "https://docs.google.com/spreadsheets/d/1nwyzZUq937rROEQN22wXF_J3S4tFaeAP-pCPw9CDJ0c/edit?gid=1224692953#gid=1224692953"

OUT_DIR <- BASE_DIR

dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

find_template <- function(base_dir, filename = "HTA_Submission_Report.docx") {
  direct <- file.path(base_dir, filename)
  if (file.exists(direct)) return(direct)
  hits <- list.files(base_dir, pattern = paste0("^", filename, "$"),
                     recursive = TRUE, full.names = TRUE)
  hits <- hits[!grepl("/~\\$", hits)]
  
  if (length(hits) == 1) return(hits)
  if (length(hits) > 1) {
    stop(sprintf(
      "Multiple copies of %s found under %s -- pick one and hardcode it:\n%s",
      filename, base_dir, paste("  -", hits, collapse = "\n")
    ))
  }
  
  listing <- tryCatch(list.files(base_dir, recursive = TRUE, pattern = "\\.docx$"),
                      error = function(e) character(0))
  stop(sprintf(
    paste0(
      "Template '%s' not found anywhere under: %s\n",
      "  .docx files actually found under BASE_DIR:\n%s"
    ),
    filename, base_dir,
    if (length(listing) > 0) paste("   -", listing, collapse = "\n") else "   (none found)"
  ))
}

TEMPLATE_DOCX <- find_template(BASE_DIR)
message("Template found at: ", TEMPLATE_DOCX)

# Quick check
.zip_ok <- tryCatch({
  z <- utils::unzip(TEMPLATE_DOCX, list = TRUE)
  "word/document.xml" %in% z$Name
}, error = function(e) FALSE)
if (!.zip_ok) {
  stop("TEMPLATE_DOCX is not a valid .docx (cannot find word/document.xml).\n",
       "Path: ", TEMPLATE_DOCX,
       "\nClose Word, re-download, or Save-As a clean copy.")
}
message("Using template: ", TEMPLATE_DOCX)

gs4_auth()

DATA_SHEET_NAME <- "Final Template"
NA_LABEL <- "No Data"
W_NS <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")


##Read Google Sheet

all_sheets <- sheet_names(SHEET_URL)
target_sheet <- if (DATA_SHEET_NAME %in% all_sheets) {
  DATA_SHEET_NAME
} else {
  match_candidates <- all_sheets[str_detect(tolower(all_sheets), "template")]
  if (length(match_candidates) > 0) match_candidates[1] else all_sheets[1]
}
message(sprintf("Reading data from sheet tab: '%s' (found tabs: %s)",
                target_sheet, paste(all_sheets, collapse = ", ")))

raw <- read_sheet(SHEET_URL, sheet = target_sheet, col_names = FALSE, col_types = "c")

group_row <- as.character(unlist(raw[1, ]))
field_row <- as.character(unlist(raw[2, ]))
sheet_data <- raw[-c(1, 2), ]

locf <- function(x) {
  for (i in seq_along(x)) {
    if (i > 1 && (is.na(x[i]) || x[i] == "")) x[i] <- x[i - 1]
  }
  x
}

slugify <- function(s) {
  s <- tolower(str_squish(replace_na(s, "")))
  s <- str_replace_all(s, "[^a-z0-9]+", "_")
  str_replace_all(s, "^_+|_+$", "")
}

group_row <- locf(group_row)
colnames(sheet_data) <- map2_chr(group_row, field_row, ~ paste(slugify(.x), slugify(.y), sep = "__"))

sheet_data <- sheet_data %>%
  filter(!is.na(intervention__intervention_ref_no) &
           intervention__intervention_ref_no != "")

message(sprintf("Interventions to process: %d", nrow(sheet_data)))


##Helpers

clean_val <- Vectorize(function(v) {
  if (length(v) == 0 || is.null(v) || is.na(v)) return(NA_LABEL)
  v <- as.character(v)
  if (str_squish(v) == "" ||
      tolower(str_squish(v)) %in% c("not_available", "not_applicable", "na", "n/a")) {
    return(NA_LABEL)
  }
  v
}, USE.NAMES = FALSE)

is_present <- function(v) {
  !(length(v) == 0 || is.null(v) || is.na(v) || str_squish(as.character(v)) == "")
}

g <- function(row, colname) {
  if (!(colname %in% names(row))) return(NA)
  v <- row[[colname]]
  if (is.na(v)) return(NA)
  v
}

##Pair a point estimate with its confidence interval
combine_ci <- function(value, ci) {
  has_v <- is_present(value)
  has_c <- is_present(ci)
  if (has_v && has_c) return(paste0(value, " (", ci, ")"))
  if (has_v) return(as.character(value))
  if (has_c) return(as.character(ci))
  NA
}

##Append an explanation/note onto a value after a hyphen
combine_note <- function(value, note, sep = " - ") {
  has_v <- is_present(value)
  has_n <- is_present(note)
  if (has_v && has_n) return(paste0(value, sep, note))
  if (has_v) return(as.character(value))
  if (has_n) return(as.character(note))
  NA
}

is_affirmative <- function(v) {
  if (!is_present(v)) return(NA)
  v <- tolower(str_squish(as.character(v)))
  if (v %in% c("yes", "y", "true", "1", "done", "conducted")) return(TRUE)
  if (v %in% c("no", "n", "false", "0", "not conducted", "not done")) return(FALSE)
  NA
}

##Match free-text database names (e.g. "PubMed, Embase") against the checkbox labels actually printed in the template
detect_databases <- function(text) {
  if (!is_present(text)) return(character(0))
  t <- tolower(as.character(text))
  known <- c(
    "PubMed/MEDLINE"                 = "pubmed|medline",
    "Embase"                         = "embase",
    "Cochrane Library"               = "cochrane",
    "African Journals Online (AJOL)" = "ajol|african journals",
    "WHO Global Index Medicus"       = "global index medicus|who global"
  )
  names(known)[map_lgl(known, ~ str_detect(t, .x))]
}

sanitize_filename <- function(s) {
  s <- str_replace_all(s, '[\\\\/:*?"<>|]', "-")
  s <- iconv(s, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "-")
  s <- str_replace_all(s, "[^\x20-\x7E]", "-")
  s <- str_squish(s)
  str_trunc(s, 120, ellipsis = "")
}

xml_escape <- function(s) {
  s <- as.character(s)
  s <- gsub("&", "&amp;", s, fixed = TRUE)
  s <- gsub("<", "&lt;", s, fixed = TRUE)
  s <- gsub(">", "&gt;", s, fixed = TRUE)
  s
}


##Annex builder (12 HBTAP criteria)
add_field_table <- function(doc, rows_list) {
  df <- tibble(
    Field = map_chr(rows_list, 1),
    Value = map_chr(rows_list, ~ clean_val(.x[[2]]))
  )
  ft <- flextable(df) %>%
    width(j = 1, width = 1.9) %>%
    width(j = 2, width = 4.9) %>%
    bold(j = 1) %>%
    bg(j = 1, bg = "#F2F2F2") %>%
    fontsize(size = 9, part = "all") %>%
    border_outer(border = fp_border(color = "black")) %>%
    border_inner(border = fp_border(color = "black")) %>%
    delete_part(part = "header")
  body_add_flextable(doc, ft)
}

add_not_assessed <- function(doc) {
  body_add_par(doc, NA_LABEL, style = "Normal")
}

h2_black <- function(doc, text) {
  body_add_par(doc, text, style = "heading 2")
}

build_annex <- function(row, ref_no, name, package) {
  annex <- read_docx()
  
  annex <- body_add_par(annex, "Evidence Synthesis Report", style = "heading 1")
  annex <- body_add_fpar(annex, fpar(ftext(name, fp_text(bold = TRUE, font.size = 13))))
  annex <- body_add_par(annex, sprintf("Intervention Ref No: %s    |    Package: %s", ref_no, package))
  justification <- g(row, "intervention__justification")
  if (is_present(justification)) {
    annex <- body_add_fpar(annex, fpar(ftext("Justification: ", fp_text(bold = TRUE))))
    annex <- body_add_par(annex, as.character(justification), style = "Normal")
  }
  annex <- body_add_par(annex,
                        paste("This report is organized against the 12 HBTAP criteria (Clinical Effectiveness; Safety; Quality;",
                              "Burden of Disease; Incidence/Prevalence; Population Impact; Equity; Cost-Effectiveness; Budgetary",
                              "Impact; Feasibility; Catastrophic Health Expenditure; Government Priorities)"))
  
##Criterion 1
  annex <- h2_black(annex, "Criterion 1: Clinical Effectiveness")
  annex <- add_field_table(annex, list(
    list("Survival Rate (95% CI)",
         combine_ci(g(row, "clinical_effectiveness__survival_rate"),
                    g(row, "clinical_effectiveness__survival_rate_ci"))),
    list("Hazard Ratio (95% CI)",
         combine_ci(g(row, "clinical_effectiveness__hazard_ratio"),
                    g(row, "clinical_effectiveness__hazard_ratio_ci"))),
    list("Odds Ratio (95% CI)",
         combine_ci(g(row, "clinical_effectiveness__odds_ratio"),
                    g(row, "clinical_effectiveness__odds_ratio_ci"))),
    list("Hospitalization Rate", g(row, "clinical_effectiveness__hospitalization_rate")),
    list("Relative Risk (95% CI)",
         combine_ci(g(row, "clinical_effectiveness__relative_risk"),
                    g(row, "clinical_effectiveness__relative_risk_ci"))),
    list("Heterogeneity",
         combine_note(g(row, "clinical_effectiveness__heterogeneity"),
                      g(row, "clinical_effectiveness__heterogeneity_explanation"))),
    list("Systematic Review Conducted", g(row, "clinical_effectiveness__conducted_sr")),
    list("Studies Identified", g(row, "clinical_effectiveness__studies_identified")),
    list("Studies Retained in Systematic Review", g(row, "clinical_effectiveness__studies_systematic")),
    list("Studies Included (Retained in Meta-Analysis)",
         combine_paren(g(row, "clinical_effectiveness__studies_included"),
                       g(row, "clinical_effectiveness__studies_meta"))),
    list("Clinical Effectiveness Notes", g(row, "clinical_effectiveness__notes_clinical_effect_est"))
  ))
  
##Criterion 2
  annex <- h2_black(annex, "Criterion 2: Safety")
  safety_fields <- list(
    list("No. of Studies", g(row, "safety__no_of_studies")),
    list("Grade", g(row, "safety__grade")),
    list("Adverse Events", g(row, "safety__adverse_events")),
    list("Implemented Locally", g(row, "safety__implemented_locally")),
    list("Notes", g(row, "safety__notes"))
  )
  if (!any(map_lgl(safety_fields, ~ is_present(.x[[2]])))) {
    annex <- add_not_assessed(annex)
  } else {
    annex <- add_field_table(annex, safety_fields)
  }
  
##Criterion 3
  annex <- h2_black(annex, "Criterion 3: Quality (regulatory approval, manufacturing/clinical standards)")
  annex <- add_not_assessed(annex)
  
##Criterion 4
  annex <- h2_black(annex, "Criterion 4: Burden of Disease")
  disease_name <- g(row, "burden_of_disease__disease_condition_name")
  icd_codes   <- g(row, "burden_of_disease__icd_11_codes")
  icd_display <- if (is_present(disease_name) && is_present(icd_codes)) {
    paste(icd_codes, "-", disease_name)
  } else {
    icd_codes
  }
  
  annex <- body_add_par(annex, "GBD Estimate", style = "Normal")
  annex <- add_field_table(annex, list(
    list("ICD-11 Codes (Disease/Condition Name)", icd_display),
    list("Morbidity (Observed cases)", g(row, "burden_of_disease__observed_morbidity")),
    list("Mortality (Observed cases)", g(row, "burden_of_disease__observed_mortality")),
    list("GBD Prevalence per 100,000", g(row, "burden_of_disease__gbd_prevalence_100000")),
    list("GBD DALYs per 100,000", g(row, "burden_of_disease__gbd_dalys_per_100000")),
    list("Morbidity Rank (KHIS Tracker)", g(row, "burden_of_disease__morbidity_rank_khis_tracker")),
    list("Mortality Rank (KHIS Tracker)", g(row, "burden_of_disease__mortality_rank_khis_tracker")),
    list("Burden Notes", g(row, "burden_of_disease__notes"))
  ))
  
  annex <- body_add_par(annex, "Bayesian Estimate, National, 95% Credible Interval", style = "Normal")
  sheet_morb_bayes  <- g(row, "burden_of_disease__morbidity_bayesian_estimates_95_cri")
  sheet_mort_bayes  <- g(row, "burden_of_disease__mortality_bayesian_estimates_95_cri")
  sheet_prev_bayes  <- g(row, "burden_of_disease__prevalence_bayesian_per_100k")
  sheet_dalys_bayes <- g(row, "burden_of_disease__dalys_per_100k")
  has_sheet_bayes <- any(map_lgl(list(sheet_morb_bayes, sheet_mort_bayes,
                                      sheet_prev_bayes, sheet_dalys_bayes), is_present))
  
  if (has_sheet_bayes) {
    annex <- add_field_table(annex, list(
      list("Estimated Morbidity, cases (95% CrI)", sheet_morb_bayes),
      list("Estimated Mortality, deaths (95% CrI)", sheet_mort_bayes),
      list("Estimated Prevalence per 100,000 (95% CrI)", sheet_prev_bayes),
      list("DALYs per 100,000 (95% CrI)", sheet_dalys_bayes)
    ))
  } else {
    annex <- add_not_assessed(annex)
  }
  
##Criterion 5
  annex <- h2_black(annex, "Criterion 5: Incidence / Prevalence")
  crit5 <- list(
    list("Estimated Target Population",
         g(row, "burden_of_disease__estimated_target_population")),
    list("Regional Localization (Burden of Disease)",
         g(row, "burden_of_disease__regional_localization")),
    list("GBD Prevalence per 100,000",
         g(row, "burden_of_disease__gbd_prevalence_100000"))
  )
  if (is_present(sheet_prev_bayes)) {
    crit5 <- append(crit5, list(list("Bayesian Estimated Prevalence per 100,000 (95% CrI)", sheet_prev_bayes)))
  }
  annex <- add_field_table(annex, crit5)
  
##Criterion 6
  annex <- h2_black(annex, "Criterion 6: Population Impact")
  annex <- add_field_table(annex, list(
    list("Target Population", g(row, "burden_of_disease__target_population")),
    list("Estimated Target Population", g(row, "burden_of_disease__estimated_target_population"))
  ))
  annex <- body_add_par(annex,
                        "No coverage/effectiveness formula (Coverage x RR x CFR) available to compute a modelled population-impact estimate.",
                        style = "Normal")
  
##Criterion 7
  annex <- h2_black(annex, "Criterion 7: Equity")
  annex <- add_field_table(annex, list(
    list("Socio-Economic Equity (E)", g(row, "equity__socio_economic_equity_e")),
    list("Regional Localization (R)", g(row, "equity__regional_localization_r")),
    list("Number Of Patients (N)", g(row, "equity__number_of_patients_n")),
    list("Equity Notes", g(row, "equity__equity_notes"))
  ))
  
##Criterion 8
  annex <- h2_black(annex, "Criterion 8: Cost-Effectiveness")
  cost_eff_fields <- list(
    list("Incremental Cost (KES)", g(row, "cost_effectiveness__incremental_cost_kes")),
    list("Incremental Effect (DALYs/QALYs)", g(row, "cost_effectiveness__incremental_effect_dalys_qalys")),
    list("ICER (KES per DALY/QALY)", g(row, "cost_effectiveness__icer_kes_per_daly_qaly")),
    list("Cost-Effectiveness Threshold", g(row, "cost_effectiveness__cost_effectiveness_threshold")),
    list("Notes", g(row, "cost_effectiveness__notes"))
  )
  if (!any(map_lgl(cost_eff_fields, ~ is_present(.x[[2]])))) {
    annex <- add_not_assessed(annex)
  } else {
    annex <- add_field_table(annex, cost_eff_fields)
  }
  
##Criterion 9
  annex <- h2_black(annex, "Criterion 9: Budgetary Impact")
  budget_fields <- list(
    list("Eligible Population", g(row, "budget_impact__eligible_population")),
    list("Target Coverage (%)", g(row, "budget_impact__target_coverage")),
    list("Number Treated", g(row, "budget_impact__number_treated")),
    list("Total Cost (KES)", g(row, "budget_impact__total_cost_kes")),
    list("Current Cost (KES)", g(row, "budget_impact__current_cost_kes")),
    list("Incremental Budget (KES)", g(row, "budget_impact__incremental_budget_kes")),
    list("Notes", g(row, "budget_impact__notes"))
  )
  if (!any(map_lgl(budget_fields, ~ is_present(.x[[2]])))) {
    annex <- add_not_assessed(annex)
  } else {
    annex <- add_field_table(annex, budget_fields)
  }
  
##Criterion 10
  annex <- h2_black(annex, "Criterion 10: Feasibility")
  annex <- body_add_par(annex, "Access to Healthcare (Service Availability & Readiness)", style = "Normal")
  annex <- add_field_table(annex, list(
    list("Service Availability (%)", g(row, "access_to_healthcare__service_availability")),
    list("Geographic Accessibility < 120 Minutes (Availability)",
         g(row, "access_to_healthcare__geographic_accessibility_120_minutes_availability")),
    list("Readiness to Offer Service (%)", g(row, "access_to_healthcare__readiness_to_offer_service")),
    list("Geographic Accessibility < 120 Minutes (Readiness)",
         g(row, "access_to_healthcare__geographic_accessibility_120_minutes_readiness")),
    list("Notes", g(row, "access_to_healthcare__notes"))
  ))
  
##Criterion 11
  annex <- h2_black(annex, "Criterion 11: Catastrophic Health Expenditure")
  che_pct  <- g(row, "catastrophic_health_expenditure__che")
  che_rat  <- g(row, "catastrophic_health_expenditure__rationale")
  che_cost <- g(row, "catastrophic_health_expenditure__cost_components_where_itemized")
  if (!any(map_lgl(list(che_pct, che_rat, che_cost), is_present))) {
    annex <- add_not_assessed(annex)
  } else {
    annex <- add_field_table(annex, list(
      list("CHE %", che_pct),
      list("Rationale", che_rat),
      list("Cost Components (where itemized)", che_cost)
    ))
  }
  
##Criterion 12
  annex <- h2_black(annex, "Criterion 12: Government Priorities")
  annex <- add_field_table(annex, list(
    list("Background", g(row, "government_priorities__background")),
    list("Govt Policies, Laws & National Health Agenda",
         g(row, "government_priorities__govt_policies_laws_national_health_agenda")),
    list("Scoring Criteria", g(row, "government_priorities__scoring_criteria")),
    list("Source Documents", g(row, "government_priorities__source_documents"))
  ))
  
  annex <- body_add_break(annex)
  annex
}

#####
##Template XML helpers
set_cell <- function(cell, text, size = 9) {
  for (p in xml_find_all(cell, "./w:p", W_NS)) xml_remove(p)
  p_xml <- sprintf(
    paste0('<w:p xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">',
           '<w:r><w:rPr><w:sz w:val="%d"/></w:rPr>',
           '<w:t xml:space="preserve">%s</w:t></w:r></w:p>'),
    size * 2, xml_escape(text)
  )
  xml_add_child(cell, read_xml(p_xml))
}

check_option <- function(cell, label) {
  runs <- xml_find_all(cell, ".//w:r", W_NS)
  if (length(runs) == 0) return(FALSE)
  texts <- map_chr(runs, function(r) {
    t <- xml_find_first(r, "./w:t", W_NS)
    if (is.na(t)) "" else xml_text(t)
  })
  full <- paste(texts, collapse = "")
  target <- paste0("\u2610 ", label)
  idx0 <- regexpr(target, full, fixed = TRUE)
  if (idx0[1] == -1) return(FALSE)
  idx0 <- idx0[1] - 1
  pos <- 0
  for (i in seq_along(runs)) {
    rlen <- nchar(texts[i])
    if (pos <= idx0 && idx0 < pos + rlen) {
      local <- idx0 - pos + 1
      old <- texts[i]
      new <- paste0(substr(old, 1, local - 1), "\u2611", substr(old, local + 1, nchar(old)))
      t_node <- xml_find_first(runs[[i]], "./w:t", W_NS)
      xml_set_text(t_node, new)
      return(TRUE)
    }
    pos <- pos + rlen
  }
  FALSE
}

get_table <- function(doc, idx1) xml_find_all(doc, "//w:body/w:tbl", W_NS)[[idx1]]
get_row   <- function(table, idx0) xml_find_all(table, ".//w:tr", W_NS)[[idx0 + 1]]
get_cell  <- function(row, idx0)   xml_find_all(row, "./w:tc", W_NS)[[idx0 + 1]]

####
bucket_outcome <- function(text) {
  t <- tolower(clean_val(text))
  if (t == tolower(NA_LABEL)) return(NA)
  if (str_detect(t, "mortality|death|survival|fatal")) return("Mortality")
  if (str_detect(t, "quality of life|qol|satisfaction")) return("Quality of life")
  if (str_detect(t, "adverse event|sae|toxicity|complication")) return("Serious adverse events")
  if (str_detect(t, "morbidity|hospitalization|progression|recovery|incidence|prevalence")) return("Morbidity")
  NA
}

####
##Fill template
fill_template <- function(template_path, ref_no, name, package, row) {
  if (!file.exists(template_path)) {
    stop(sprintf(
      "Template not found at: %s\nCurrent working directory: %s\nDirectory listing:\n%s",
      template_path, getwd(),
      paste(" -", list.files(dirname(template_path)), collapse = "\n")
    ))
  }
  template_path <- normalizePath(template_path, winslash = "/", mustWork = TRUE)
  
  if (file.info(template_path)$size < 1000) {
    stop("Template file is suspiciously small (< 1 KB). Is it empty or still syncing?")
  }
  
  zip_list <- tryCatch(utils::unzip(template_path, list = TRUE), error = function(e) NULL)
  if (is.null(zip_list) || !"word/document.xml" %in% zip_list$Name) {
    stop("Template is not a valid .docx (cannot find word/document.xml).\nPath: ", template_path)
  }
  
  tmp_docx <- tempfile(fileext = ".docx")
  if (!file.copy(template_path, tmp_docx, overwrite = TRUE)) {
    stop("Failed to copy template to temp location")
  }
  
  tmp_dir <- tempfile(pattern = "docx_")
  dir.create(tmp_dir)
  
  unzip_ok <- tryCatch({
    utils::unzip(tmp_docx, exdir = tmp_dir)
    TRUE
  }, warning = function(w) {
    message("Unzip warning: ", conditionMessage(w))
    FALSE
  }, error = function(e) {
    message("Unzip error: ", conditionMessage(e))
    FALSE
  })
  
  unlink(tmp_docx)
  
  doc_xml_path <- file.path(tmp_dir, "word", "document.xml")
  if (!unzip_ok || !file.exists(doc_xml_path)) {
    unlink(tmp_dir, recursive = TRUE)
    stop("document.xml missing after unzip of template. Is the template a valid .docx?")
  }
  
  doc <- read_xml(doc_xml_path)
  
##Table 1: Systematic Review/Literature Search
  t0 <- get_table(doc, 1)
  
  sr_conducted <- g(row, "clinical_effectiveness__conducted_sr")
  sr_affirmative <- is_affirmative(sr_conducted)
  if (isTRUE(sr_affirmative)) {
    check_option(get_cell(get_row(t0, 1), 1), "Yes")
  } else if (isFALSE(sr_affirmative)) {
    check_option(get_cell(get_row(t0, 1), 1), "No")
  }
  
  search_date <- g(row, "clinical_effectiveness__search_date")
  if (is_present(search_date)) {
    set_cell(get_cell(get_row(t0, 2), 1), as.character(search_date))
  }
  
  databases_raw <- g(row, "clinical_effectiveness__databases")
  for (db in detect_databases(databases_raw)) {
    check_option(get_cell(get_row(t0, 3), 1), db)
  }
  
  studies_identified <- g(row, "clinical_effectiveness__studies_identified")
  if (is_present(studies_identified)) {
    set_cell(get_cell(get_row(t0, 4), 1), as.character(studies_identified))
  }
  
  studies_included <- g(row, "clinical_effectiveness__studies_included")
  if (is_present(studies_included)) {
    set_cell(get_cell(get_row(t0, 5), 1), as.character(studies_included))
  }
  design      <- g(row, "clinical_effectiveness__study_design")
  outcome_val <- g(row, "clinical_effectiveness__outcome")
  
  effect_parts <- character(0)
  add_effect <- function(label, value, ci) {
    combined <- combine_ci(value, ci)
    if (is_present(combined)) effect_parts <<- c(effect_parts, paste0(label, "=", combined))
  }
  add_effect("Survival", g(row, "clinical_effectiveness__survival_rate"),
             g(row, "clinical_effectiveness__survival_rate_ci"))
  add_effect("HR",       g(row, "clinical_effectiveness__hazard_ratio"),
             g(row, "clinical_effectiveness__hazard_ratio_ci"))
  add_effect("OR",       g(row, "clinical_effectiveness__odds_ratio"),
             g(row, "clinical_effectiveness__odds_ratio_ci"))
  add_effect("RR",       g(row, "clinical_effectiveness__relative_risk"),
             g(row, "clinical_effectiveness__relative_risk_ci"))
  effect_summary <- if (length(effect_parts) > 0) paste(effect_parts, collapse = "; ") else NA
  
  limitations <- combine_note(g(row, "clinical_effectiveness__heterogeneity"),
                              g(row, "clinical_effectiveness__heterogeneity_explanation"))
  limitations <- combine_note(limitations, g(row, "clinical_effectiveness__notes_clinical_effect_est"))
  
##Table 2: Key Evidence Summary
  t1 <- get_table(doc, 2)
  has_evidence_row <- any(map_lgl(list(design, outcome_val, effect_summary, limitations), is_present))
  
  if (!has_evidence_row) {
    set_cell(get_cell(get_row(t1, 1), 1), "-")
  } else {
    r <- get_row(t1, 1)
    cells <- xml_find_all(r, "./w:tc", W_NS)
    vals <- c(
      "1", clean_val(design), NA_LABEL,
      NA_LABEL, NA_LABEL, clean_val(outcome_val),
      clean_val(effect_summary), clean_val(limitations)
    )
    for (j in seq_along(vals)) set_cell(cells[[j]], vals[j], size = 7.5)
  }
  
##Table 3: GRADE Evidence Profile
  t2 <- get_table(doc, 3)
  outcome_names <- c("Mortality", "Morbidity", "Quality of life", "Serious adverse events")
  bucket <- bucket_outcome(outcome_val)
  
  if (!is.na(bucket)) {
    r_idx0 <- match(bucket, outcome_names)
    row_node <- get_row(t2, r_idx0)
    cells <- xml_find_all(row_node, "./w:tc", W_NS)
    
    studies_n <- combine_paren(studies_included, g(row, "clinical_effectiveness__studies_meta"))
    if (is_present(studies_n)) set_cell(cells[[2]], as.character(studies_n), size = 7)
    if (is_present(design))    set_cell(cells[[3]], as.character(clean_val(design)), size = 7)
    if (is_present(effect_summary)) {
      set_cell(cells[[9]], str_trunc(as.character(effect_summary), 220), size = 7)
    }
  }
  
  # Table 14 (Equity)
  t13 <- get_table(doc, 14)
  
  list(doc = doc, tmp_dir = tmp_dir, table14 = t13)
}


##Merge annex + filled template and write final .docx
merge_and_save <- function(annex_doc, filled_result, out_path) {
  annex_tmp <- tempfile(fileext = ".docx")
  print(annex_doc, target = annex_tmp)
  
  annex_zip_dir <- tempfile(pattern = "annex_")
  dir.create(annex_zip_dir)
  utils::unzip(annex_tmp, exdir = annex_zip_dir)
  
  annex_xml_path <- file.path(annex_zip_dir, "word", "document.xml")
  if (!file.exists(annex_xml_path)) {
    unlink(c(annex_tmp, annex_zip_dir), recursive = TRUE)
    stop("Could not extract annex document.xml")
  }
  
  annex_xml  <- read_xml(annex_xml_path)
  annex_body <- xml_find_first(annex_xml, "//w:body", W_NS)
  sect <- xml_find_first(annex_body, "./w:sectPr", W_NS)
  if (!is.na(sect)) xml_remove(sect)
  
  tmpl_doc  <- filled_result$doc
  tmpl_body <- xml_find_first(tmpl_doc, "//w:body", W_NS)
  
  annex_children <- xml_children(annex_body)
  if (length(annex_children) > 0) {
    first_tmpl_child <- xml_children(tmpl_body)[[1]]
    for (child in annex_children) {
      xml_add_sibling(first_tmpl_child, child, .where = "before", .copy = TRUE)
    }
  }
  
  xml2::write_xml(tmpl_doc, file.path(filled_result$tmp_dir, "word", "document.xml"))

  if (grepl("^/", out_path) || grepl("^[A-Za-z]:", out_path)) {
    out_dir_abs <- dirname(out_path)
  } else {
    out_dir_abs <- file.path(BASE_DIR, dirname(out_path))
  }
  dir.create(out_dir_abs, showWarnings = FALSE, recursive = TRUE)
  out_dir_abs  <- normalizePath(out_dir_abs, winslash = "/", mustWork = TRUE)
  out_path_abs <- file.path(out_dir_abs, basename(out_path))
  tmp_zip <- tempfile(fileext = ".docx")
  
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    if (dir.exists(filled_result$tmp_dir)) unlink(filled_result$tmp_dir, recursive = TRUE)
    if (dir.exists(annex_zip_dir)) unlink(annex_zip_dir, recursive = TRUE)
    if (file.exists(annex_tmp)) unlink(annex_tmp)
    if (file.exists(tmp_zip)) unlink(tmp_zip)
  }, add = TRUE)
  
  setwd(filled_result$tmp_dir)
  files_to_zip <- list.files(".", recursive = TRUE, all.files = TRUE, no.. = TRUE)
  
  status <- utils::zip(
    zipfile = tmp_zip,
    files   = files_to_zip,
    flags   = "-r9X"
  )
  setwd(old_wd)
  
  if (!file.exists(tmp_zip) || isTRUE(file.info(tmp_zip)$size < 1000)) {
    stop("zip failed to create temp file: ", tmp_zip,
         " (status=", paste(status, collapse = ","), ")")
  }
  
  if (file.exists(out_path_abs)) file.remove(out_path_abs)
  ok <- file.copy(tmp_zip, out_path_abs, overwrite = TRUE)
  if (!ok || !file.exists(out_path_abs)) {
    stop("file.copy failed: ", tmp_zip, " -> ", out_path_abs)
  }
  
  invisible(out_path_abs)
}
############
##Main loop
###########
seen_names <- new.env(parent = emptyenv())
generated  <- character(0)
failed     <- character(0)

for (i in seq_len(nrow(sheet_data))) {
  row <- sheet_data[i, ]
  
  ref_no  <- clean_val(g(row, "intervention__intervention_ref_no"))
  name    <- clean_val(g(row, "intervention__intervention_name"))
  package <- clean_val(g(row, "intervention__package"))
  package_for_filename <- if (package == NA_LABEL) "Unspecified Package" else package
  
  message(sprintf("Processing %d/%d: %s", i, nrow(sheet_data), ref_no))
  
  tryCatch({
    annex_doc <- build_annex(row, ref_no, name, package)
    filled    <- fill_template(TEMPLATE_DOCX, ref_no, name, package, row)
    
##Equity table
    t13  <- filled$table14
    eq_e <- g(row, "equity__socio_economic_equity_e")
    eq_r <- g(row, "equity__regional_localization_r")
    eq_n <- g(row, "equity__number_of_patients_n")
    
    if (is_present(eq_e)) set_cell(get_cell(get_row(t13, 1), 2), eq_e, size = 8.5)
    if (is_present(eq_r)) set_cell(get_cell(get_row(t13, 2), 2), eq_r, size = 8.5)
    if (is_present(eq_n)) {
      set_cell(get_cell(get_row(t13, 6), 2),
               paste0(eq_n, " (see also Burden of Disease Regional Localization)"),
               size = 8.5)
    }
    
##Identification header at the top of the template section
    body <- xml_find_first(filled$doc, "//w:body", W_NS)
    first_child <- xml_children(body)[[1]]
    hdr_xml <- sprintf(
      paste0('<w:p xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">',
             '<w:r><w:rPr><w:b/><w:sz w:val="22"/></w:rPr>',
             '<w:t xml:space="preserve">%s</w:t></w:r></w:p>'),
      xml_escape(sprintf("%s  |  Ref No: %s  |  Package: %s", name, ref_no, package))
    )
    xml_add_sibling(first_child, read_xml(hdr_xml), .where = "before")
    
##Unique filename
    base_name <- sanitize_filename(paste0(ref_no, "_", package_for_filename))
    if (exists(base_name, envir = seen_names, inherits = FALSE)) {
      n <- get(base_name, envir = seen_names) + 1
      assign(base_name, n, envir = seen_names)
      fname <- paste0(base_name, " (dup", n, ").docx")
    } else {
      assign(base_name, 1, envir = seen_names)
      fname <- paste0(base_name, ".docx")
    }
    
    out_path <- file.path(OUT_DIR, fname)
    
    merge_and_save(annex_doc, filled, out_path)
    generated <- c(generated, fname)
    message(sprintf("[%d/%d] written → %s", i, nrow(sheet_data), fname))
    
  }, error = function(e) {
    failed <<- c(failed, ref_no)
    message(sprintf("[%d/%d] FAILED for %s: %s", i, nrow(sheet_data), ref_no, conditionMessage(e)))
  })
}

message(sprintf("\nDone. %d reports written to %s/", length(generated), OUT_DIR))
if (length(failed) > 0) {
  message(sprintf("%d failed: %s", length(failed), paste(failed, collapse = ", ")))
}
if (length(generated) > 0) {
  message("First few files:\n  ", paste(head(generated, 10), collapse = "\n  "))
}
