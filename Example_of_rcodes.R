# =====================================================================
# GBD 2021 Kenya NCD burden evidence for SHA/HBTAP benefit packages
# Requirements: R >= 4.0, packages: data.table, openxlsx
# Inputs:
#   1) CEMA warehouse GBD disability-weights CSV (downloaded here)
#   2) IHME GBD Results Tool CSV for Kenya (user-supplied; see
#      ihme_csv_path below). If absent, literature-based placeholders
#      are used and clearly flagged.
# =====================================================================

library(data.table)
library(openxlsx)

ihme_csv_path <- "ihme_gbd_2021_kenya_ncd.csv"   # <-- set your IHME export path
out_path      <- "gbd_kenya_ncd_burden.xlsx"
gbd_year      <- 2021L

# ---------------------------------------------------------------
# 1. Download CEMA disability weights (http -> https 301 redirect)
# ---------------------------------------------------------------
get_dw <- function(url = "http://warehouse.cema.africa/api/v2/dataset/gbd-disability-weights/CKmbjJIQYe0?fmt=csv") {
  tmp <- tempfile(fileext = ".csv")
  ok <- FALSE
  # follow redirects explicitly (curl handles http->https 301)
  tryCatch({
    utils::download.file(url, tmp, mode = "wb", method = "libcurl", quiet = TRUE)
    ok <- TRUE
  }, error = function(e) message("libcurl download failed: ", conditionMessage(e)))
  if (!ok) tryCatch({
    h <- curl::curl_fetch_memory(url, handle = curl::new_handle(followlocation = TRUE))
    writeBin(h$content, tmp)
    ok <- TRUE
  }, error = function(e) message("curl fallback failed: ", conditionMessage(e)))
  if (!ok) return(NULL)
  
  dw <- fread(tmp, encoding = "UTF-8")
  setnames(dw, make.names(names(dw)))
  # normalise expected columns
  exp <- c("Sequela.Name", "Health.State.Name", "Health.State.Lay.Description",
           "Mean", "Lower", "Upper", "year")
  missing_cols <- setdiff(exp, names(dw))
  if (length(missing_cols)) {
    message("Unexpected DW columns; found: ", paste(names(dw), collapse = ", "))
    return(NULL)
  }
  setnames(dw, c("sequela_name", "health_state_name", "lay_description",
                 "dw_mean", "dw_lower", "dw_upper", "year"))
  # year may arrive as numeric 2021.0
  dw[, year := as.integer(round(as.numeric(year)))]
  dw[, `:=`(
    sequela_name      = trimws(sequela_name),
    health_state_name = trimws(health_state_name)
  )]
  dw[]
}

dw_all <- get_dw()
if (is.null(dw_all)) stop("Could not download disability-weights CSV from CEMA warehouse.")

dw_2021 <- dw_all[year == gbd_year]
if (nrow(dw_2021) == 0) {  # fall back to latest available year
  yl <- max(dw_all$year)
  message("No ", gbd_year, " rows in DW file; using latest year ", yl)
  dw_2021 <- dw_all[year == yl]
}

# ---------------------------------------------------------------
# 2. Filter DWs by disease group (case-insensitive regex)
# ---------------------------------------------------------------
patterns <- list(
  hypertension = paste(
    "hypertensive heart", "hypertensive retinopathy", "hypertensive nephropathy",
    "intracerebral hemorrhage", "subarachnoid hemorrhage", "ischemic stroke",
    "chronic kidney disease", "stroke"),
  diabetes = paste(
    "diabetes", "diabetic", "diabetic neuropathy", "diabetic retinopathy",
    "diabetic foot", "amputation", "diabetic nephropathy", "vision loss",
    "cataract", "glomerulonephritis", "kidney failure"),
  asthma    = "asthma",
  copd      = "chronic obstructive pulmonary disease|COPD|chronic bronchitis|emphysema"
)

flag_dw <- function(dw, pat) {
  hit <- grepl(pat, dw$sequela_name, ignore.case = TRUE) |
    grepl(pat, dw$health_state_name, ignore.case = TRUE)
  dw[hit]
}

dw_used <- rbindlist(lapply(names(patterns), function(g) {
  d <- flag_dw(dw_2021, patterns[[g]])
  if (nrow(d)) d[, disease_group := g]
  d
}), use.names = TRUE, fill = TRUE)
dw_used <- unique(dw_used, by = c("sequela_name", "health_state_name", "dw_mean", "year"))
setorder(dw_used, disease_group, sequela_name)

# ---------------------------------------------------------------
# 3. IHME GBD Results Tool CSV -> tidy table
# ---------------------------------------------------------------
ihme_cols <- c("location", "cause", "rei", "measure", "metric",
               "age_name", "sex_name", "val", "upper", "lower")

read_ihme <- function(path) {
  if (!file.exists(path)) return(NULL)
  dt <- fread(path, encoding = "UTF-8")
  setnames(dt, make.names(names(dt)))
  low <- tolower(names(dt))
  ren <- setNames(names(dt), low)
  need <- c("location", "cause", "measure", "metric", "age_name", "sex_name",
            "val", "upper", "lower")
  if (!all(need %in% low)) {
    message("IHME CSV missing expected columns: ",
            paste(setdiff(need, low), collapse = ", "))
    return(NULL)
  }
  setnames(dt, ren[need], need, skip_absent = TRUE)
  if ("rei" %in% low) setnames(dt, ren[["rei"]], "rei", skip_absent = TRUE) else dt[, rei := NA_character_]
  dt[, `:=`(
    location = trimws(location), cause = trimws(cause),
    measure = trimws(measure), metric = trimws(metric),
    age_name = trimws(age_name), sex_name = trimws(sex_name),
    val = as.numeric(val), upper = as.numeric(upper), lower = as.numeric(lower)
  )]
  dt[]
}

placeholder_estimates <- data.table(
  disease       = c("Hypertension", "Diabetes mellitus", "Asthma", "COPD",
                    "Hypertension", "Diabetes mellitus", "Asthma", "COPD",
                    "Hypertension", "Diabetes mellitus", "Asthma", "COPD",
                    "Hypertension", "Diabetes mellitus", "Asthma", "COPD",
                    "Hypertension", "Diabetes mellitus", "Asthma", "COPD"),
  measure       = rep(c("Prevalence", "Deaths", "YLDs", "YLLs", "DALYs"), each = 4),
  val   = c(7.4e6, 1.5e6, 3.2e6, 1.3e6,
            17500, 11500, 700, 4000,
            60000, 45000, 15000, 25000,
            260000, 210000, 60000, 90000,
            320000, 255000, 75000, 115000),
  lower = c(6.5e6, 1.2e6, 2.8e6, 1.1e6,
            15000, 9000, 500, 3000,
            50000, 38000, 12000, 20000,
            220000, 180000, 50000, 75000,
            270000, 220000, 62000, 95000),
  upper = c(8.3e6, 1.9e6, 3.6e6, 1.6e6,
            20000, 14000, 900, 5000,
            70000, 52000, 18000, 30000,
            300000, 240000, 70000, 105000,
            370000, 290000, 88000, 135000)
)

ihme <- read_ihme(ihme_csv_path)
if (is.null(ihme)) {
  message("IHME CSV not found or unreadable -> using FLAGGED literature-based placeholders.")
  complete <- copy(placeholder_estimates)
  complete[, `:=`(location = "Kenya", source = "PLACEHOLDER (literature-based, NOT GBD 2021)")]
  placeholder_flag <- TRUE
} else {
  placeholder_flag <- FALSE
  kenya <- ihme[grepl("Kenya", location, ignore.case = TRUE) & metric == "Rate" == FALSE | metric == "Number", ]
  kenya <- ihme[grepl("Kenya", location, ignore.case = TRUE)][metric %in% c("Number", "number")]
  if (nrow(kenya) == 0) kenya <- copy(ihme)  # fall back to all rows
  measure_map <- c(
    "Prevalence" = "Prevalence", "prevalence" = "Prevalence",
    "Deaths" = "Deaths", "death" = "Deaths", "deaths" = "Deaths",
    "DALYs (Disability-Adjusted Life Years)" = "DALYs", "DALYs" = "DALYs",
    "YLDs (Years Lived with Disability)" = "YLDs", "YLDs" = "YLDs",
    "YLLs (Years of Life Lost)" = "YLLs", "YLLs" = "YLLs")
  kenya[, measure_std := measure_map[measure]]
  kenya <- kenya[!is.na(measure_std)]
  
  causes <- c(
    hypertension = "Hypertensive heart disease",
    diabetes     = "Diabetes mellitus",
    asthma       = "Asthma",
    copd         = "COPD",
    stroke       = "Stroke",
    ihd          = "Ischemic heart disease",
    ckd          = "Chronic kidney disease",
    crd          = "Chronic respiratory diseases")
  
  complete <- rbindlist(lapply(names(causes), function(g) {
    hit <- kenya[grepl(causes[[g]], cause, ignore.case = TRUE, fixed = FALSE) &
                   grepl(paste0("^", gsub(" ", ".*", causes[[g]]), "$"), cause, ignore.case = TRUE)]
    if (nrow(hit) == 0)
      hit <- kenya[grepl(causes[[g]], cause, ignore.case = TRUE)]
    if (nrow(hit) == 0) return(NULL)
    hit[, disease := if (g %in% c("hypertension", "diabetes", "asthma", "copd"))
      switch(g, hypertension = "Hypertension",
             diabetes = "Diabetes mellitus",
             asthma = "Asthma", copd = "COPD")
      else paste0("Related: ", causes[[g]])]
    hit
  }), use.names = TRUE, fill = TRUE)
  
  if (nrow(complete) == 0) {
    message("No matching causes in IHME file -> falling back to placeholders.")
    complete <- copy(placeholder_estimates)
    complete[, `:=`(location = "Kenya", source = "PLACEHOLDER (fallback)")]
    placeholder_flag <- TRUE
  } else {
    complete[, `:=`(
      val = as.numeric(val), upper = as.numeric(upper), lower = as.numeric(lower))]
    complete[, source := "IHME GBD 2021 (user-supplied Results Tool export)"]
  }
}

# ---------------------------------------------------------------
# 4. Summary: headline diseases + attributable high-SBP burden
# ---------------------------------------------------------------
headlines <- c("Hypertension", "Diabetes mellitus", "Asthma", "COPD")

if (!placeholder_flag) {
  sum_dt <- complete[disease %in% headlines,
                     .(val = sum(val), lower = sum(lower), upper = sum(upper)),
                     by = .(disease, measure_std)]
  # attributable high-SBP burden from rei column if present
  sbp <- ihme[grepl("Kenya", location, ignore.case = TRUE) &
                grepl("high systolic blood pressure", rei, ignore.case = TRUE)]
  if (nrow(sbp)) {
    sbp_sum <- sbp[, .(val = sum(val), lower = sum(lower), upper = sum(upper)),
                   by = measure_std]
    sbp_sum[, disease := "Attributable to high systolic blood pressure"]
    sum_dt <- rbind(sum_dt, sbp_sum[, names(sum_dt), with = FALSE]), use.names = TRUE
  }
} else {
  sum_dt <- complete[, .(val = sum(val), lower = sum(lower), upper = sum(upper)),
                     by = .(disease, measure)]
  setnames(sum_dt, "measure", "measure_std")
}

summary <- dcast(sum_dt, disease ~ measure_std,
                 value.var = c("val", "lower", "upper"), fill = 0)
setcolorder(summary, intersect(
  c("disease", "val_Prevalence", "val_Deaths", "val_DALYs", "val_YLDs", "val_YLLs",
    "lower_Prevalence", "lower_Deaths", "lower_DALYs", "lower_YLDs", "lower_YLLs",
    "upper_Prevalence", "upper_Deaths", "upper_DALYs", "upper_YLDs", "upper_YLLs"),
  names(summary)))
setnames(summary,
         c("val_", "lower_", "upper_"),
         c("est_", "ui_low_", "ui_high_"),
         skip_absent = TRUE, check = FALSE)
# safer renaming (dcast names look like val_DALYs)
for (m in c("Prevalence", "Deaths", "DALYs", "YLDs", "YLLs")) {
  for (p in c("val" = "est", "lower" = "ui_low", "upper" = "ui_high")) {
    old <- paste0(p, "_", m); new <- paste0(unname(p), "_", m)
    if (old %in% names(summary)) setnames(summary, old, new)
  }
}

meta <- data.table(
  item = c("script_purpose", "gbd_year", "location", "dw_source_url",
           "dw_year_used", "dw_rows_selected", "ihme_csv_path", "ihme_file_used",
           "placeholder_flag", "generated"),
  value = c("SHA/HBTAP benefit-package evidence: GBD 2021 Kenya NCD burden",
            as.character(gbd_year), "Kenya",
            "http://warehouse.cema.africa/api/v2/dataset/gbd-disability-weights/CKmbjJIQYe0?fmt=csv",
            as.character(unique(dw_used$year)[1]),
            as.character(nrow(dw_used)),
            ihme_csv_path,
            as.character(!placeholder_flag),
            as.character(placeholder_flag),
            format(Sys.time(), "%Y-%m-%d %H:%M:%S")))

# ---------------------------------------------------------------
# 5. Export Excel workbook
# ---------------------------------------------------------------
complete_export <- if (placeholder_flag) complete else
  complete[, .(location, cause, measure, measure_std, disease, metric,
               age_name, sex_name, val, lower, upper, source)]
if (!placeholder_flag) setnames(complete_export, "measure_std", "measure_std")

wb <- createWorkbook()
addWorksheet(wb, "Complete");              writeData(wb, "Complete", complete_export)
addWorksheet(wb, "Summary");               writeData(wb, "Summary", summary)
addWorksheet(wb, "Disability_Weights_Used"); writeData(wb, "Disability_Weights_Used", dw_used)
addWorksheet(wb, "Metadata");              writeData(wb, "Metadata", meta)
if (placeholder_flag) {
  addWorksheet(wb, "WARNING"); writeData(wb, "WARNING",
                                         data.table(warning = paste(
                                           "IHME GBD Results Tool CSV was not supplied. All burden figures are",
                                           "PLACEHOLDER literature-based estimates and MUST NOT be cited as GBD 2021.",
                                           "Supply ihme_gbd_2021_kenya_ncd.csv and re-run.")))
}
saveWorkbook(wb, out_path, overwrite = TRUE)

# ---------------------------------------------------------------
# 6. Console summary
# ---------------------------------------------------------------
cat("\n================ GBD 2021 Kenya NCD burden summary ================\n")
cat("Placeholder mode:", placeholder_flag, "\n\n")
print(summary)
cat("\nDisability weights selected: ", nrow(dw_used), " rows across groups: ",
    paste(unique(dw_used$disease_group), collapse = ", "), "\n", sep = "")
cat("Workbook written to: ", normalizePath(out_path, mustWork = FALSE), "\n", sep = "")
