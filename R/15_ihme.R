# =============================================================================
# 15_ihme.R - IHME GBD estimates set beside the eight methods
# -----------------------------------------------------------------------------
# Source : merged_gbd_data.csv (GBD 2023 Results Tool extract; Kenya and 47
#          counties). All ages, both sexes, Number and Rate per 100,000,
#          averaged over the GBD years inside the estimation window.
#          IHME_GBD_cancer_deaths_Kenya_2021.xlsx adds 2023 national incidence
#          for single cancers (its deaths are 2021 and incomplete, so unused).
# Only causes with the same name in the dashboard hierarchy are matched. Parent
# causes are not summed: the extract holds only some of their children.
# IHME figures are modelled and are shown for comparison only; they are not used
# in any estimate. The trimmed table is cached in Cache/ (keep IHME data and the
# cache off GitHub).
# =============================================================================
IHME_CSV    <- "merged_gbd_data.csv"
IHME_CANCER <- "IHME_GBD_cancer_deaths_Kenya_2021.xlsx"
IHME_CACHE  <- "Cache/ihme_gbd_slice.rds"
IHME_MEASURES <- c("Deaths" = "deaths", "YLLs (Years of Life Lost)" = "yll", "YLDs (Years Lived with Disability)" = "yld",
                   "DALYs (Disability-Adjusted Life Years)" = "dalys", "Incidence" = "inc", "Prevalence" = "prev")

ihme_slice <- function() {
  library(data.table)
  if (!file.exists(IHME_CSV)) return(if (file.exists(IHME_CACHE)) readRDS(IHME_CACHE)$data else NULL)
  stamp <- paste("v1", file.size(IHME_CSV), as.numeric(file.mtime(IHME_CSV)))
  if (file.exists(IHME_CACHE)) { c0 <- readRDS(IHME_CACHE); if (identical(c0$stamp, stamp)) return(c0$data) }
  x <- fread(IHME_CSV, select = c("measure_name", "location_name", "sex_name", "age_name", "cause_name", "metric_name", "year", "val", "upper", "lower"))
  x <- x[age_name == "All ages" & sex_name == "Both" & metric_name %in% c("Number", "Rate") & year >= 2020]
  x <- unique(x[, c("age_name", "sex_name") := NULL])        # the extract repeats some downloads
  dup <- x[, .N, by = .(measure_name, location_name, cause_name, metric_name, year)][N > 1, .N]
  if (dup) message("[ihme] ", dup, " series have differing repeated values; their mean is used")
  x <- x[, .(val = mean(val), upper = mean(upper), lower = mean(lower)), by = .(measure_name, location_name, cause_name, metric_name, year)]
  saveRDS(list(stamp = stamp, data = x), IHME_CACHE); x
}

# gbd: hierarchy with cause_name and cause_key; counties: data frame with ck (dashboard order)
bod_ihme <- function(years, gbd, counties) {
  library(data.table)
  x <- ihme_slice()
  if (is.null(x)) return(NULL)
  norm <- function(s) gsub("[^a-z0-9]", "", gsub("ischaemic", "ischemic", tolower(s)))
  keys <- c(counties$ck, "kenya")
  x <- x[year %in% years]
  if (!nrow(x)) return(NULL)
  used <- sort(unique(x$year))
  x[, `:=`(node = gbd$cause_key[match(norm(cause_name), norm(gbd$cause_name))],
           a = match({ k <- .ckey(location_name); k[k == "nairobicity"] <- "nairobi"; k }, keys), m = unname(IHME_MEASURES[measure_name]))]
  unmatched <- sort(unique(x[is.na(node), cause_name]))
  x <- x[!is.na(node) & !is.na(a) & !is.na(m)]
  y <- x[, .(val = mean(val), lower = mean(lower), upper = mean(upper)), by = .(node, m, metric_name, a)]
  causes <- lapply(split(y, y$node), function(d) lapply(split(d, d$m), function(z) {
    pick <- function(mt, col) { v <- rep(NA_real_, length(keys)); s <- z[metric_name == mt]; v[s$a] <- signif(s[[col]], 5); v }
    list(n = pick("Number", "val"), lo = pick("Number", "lower"), hi = pick("Number", "upper"), r = pick("Rate", "val"),
         rlo = pick("Rate", "lower"), rhi = pick("Rate", "upper")) }))
  # national incidence of single cancers, 2023
  cancer <- list()
  if (file.exists(IHME_CANCER) && 2023 %in% years) {
    cc <- as.data.table(openxlsx::read.xlsx(IHME_CANCER, sheet = "Incidence_BothSexes_2023"))
    cc[, node := gbd$cause_key[match(norm(Cause), norm(gbd$cause_name))]]
    cc <- cc[!is.na(node) & !node %in% names(causes) & !Cause %in% c("Neoplasms", "Other neoplasms")]
    for (i in seq_len(nrow(cc))) cancer[[cc$node[i]]] <- list(n = cc$Incidence_number[i], lo = cc$Incidence_lower[i], hi = cc$Incidence_upper[i],
      r = cc$Rate_per_100k[i], rlo = cc$Rate_lower[i], rhi = cc$Rate_upper[i])
  }
  cat(sprintf("[ihme] %d causes matched (national and county), %d cancers with national incidence | GBD years %s | not matched: %s\n",
              length(causes), length(cancer), paste(used, collapse = ", "), paste(unmatched, collapse = "; ")))
  list(years = used, causes = causes, cancer = cancer, unmatched = unmatched)
}
