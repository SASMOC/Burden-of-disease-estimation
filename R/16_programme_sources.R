# =============================================================================
# R/16_programme_sources.R
# Programme-specific county counts that SET the Triangulated cases (like TB).
# Each row of config/programme_sources.csv names a cause, a file and the
# column(s) holding the total patients in a year (new + revisits) per county.
# Per county the value is the mean of the yearly totals over the window years
# the county reported (zero or missing years are ignored).
# Switch a source off by setting use = 0. Add a source by adding a row.
# format: wide_year = columns "<name> <year>", rows = counties (organisationunitname)
#         long_data = Data / Period / Organisation unit / Value
#         wide_rows = one row per county and year (periodid, organisationunitname)
# =============================================================================
bod_programme_sources <- function(years, ckey, cause_key_of, path = "config/programme_sources.csv") {
  reg <- tryCatch(data.table::fread(path), error = function(e) NULL)
  if (is.null(reg)) return(list())
  reg <- reg[use == 1]
  num <- function(v) suppressWarnings(as.numeric(gsub(",", "", as.character(v))))
  out <- list()
  for (i in seq_len(nrow(reg))) {
    r <- reg[i]; sel <- trimws(strsplit(r$select, ";", fixed = TRUE)[[1]])
    res <- tryCatch({
      long <- switch(r$format,
        wide_year = {
          x <- data.table::as.data.table(readr::read_csv(r$file, show_col_types = FALSE, progress = FALSE, col_types = readr::cols(.default = "c"), name_repair = "minimal"))
          ck <- ckey(sub(" County$", "", x$organisationunitname))
          data.table::rbindlist(lapply(years, function(y) {
            cols <- which(names(x) %in% paste(sel, y))
            if (!length(cols)) return(NULL)
            v <- rowSums(sapply(cols, function(j) num(x[[j]])), na.rm = TRUE)
            data.table::data.table(ck = ck, year = y, v = v)
          }))
        },
        long_data = {
          x <- data.table::as.data.table(readr::read_csv(r$file, show_col_types = FALSE, progress = FALSE, col_types = readr::cols(.default = "c")))
          x <- x[Data %in% sel & suppressWarnings(as.numeric(Period)) %in% years]
          x[, .(ck = ckey(sub(" County$", "", `Organisation unit`)), year = as.numeric(Period), v = num(Value))]
        },
        wide_rows = {
          x <- data.table::fread(r$file, showProgress = FALSE)
          x <- x[periodid %in% years]
          data.table::data.table(ck = ckey(sub(" County$", "", x$organisationunitname)), year = x$periodid,
                                 v = rowSums(sapply(sel, function(s) num(x[[s]])), na.rm = TRUE))
        })
      long <- long[!is.na(ck) & is.finite(v) & v > 0]
      long <- long[, .(v = sum(v)), by = .(ck, year)]
      long[, .(v = mean(v), n_years = .N), by = ck]
    }, error = function(e) { message("   programme source skipped (", r$cause_name, "): ", conditionMessage(e)); NULL })
    k <- cause_key_of(r$cause_name)
    if (is.null(res) || !nrow(res) || is.na(k)) { if (is.na(k)) message("   programme source skipped (", r$cause_name, "): cause not in hierarchy"); next }
    out[[r$cause_name]] <- list(node = k, value = as.list(setNames(round(res$v), res$ck)),
      source = paste0(r$label, ": ", r$definition), exclude = if ("exclude" %in% names(r) && !is.na(r$exclude) && nzchar(r$exclude)) strsplit(r$exclude, ";", fixed = TRUE)[[1]] else character(0), label = r$label, definition = r$definition, counties = nrow(res), file = r$file)
  }
  out
}

# ---------------------------------------------------------------------------
# Other county counts that can only RAISE the Triangulated cases (partial
# sources: procedures, dialysis, test positives, programme reports).
# config/floor_sources.csv: one row per source, `codes` = ICD-11 prefixes the
# count applies to, `years` = years averaged (zero or missing ignored).
# format: wide_year | rows (county and year columns) | sha16 | sha19
# ---------------------------------------------------------------------------
bod_floor_sources <- function(years, ckey, path = "config/floor_sources.csv") {
  reg <- tryCatch(data.table::fread(path, colClasses = "character"), error = function(e) NULL)
  if (is.null(reg)) return(list())
  reg <- reg[use == "1"]
  num <- function(v) suppressWarnings(as.numeric(gsub(",", "", as.character(v), useBytes = TRUE)))
  cache <- new.env()
  read_any <- function(f, sheet = NULL, startRow = 1) {
    id <- paste(f, sheet); if (!is.null(cache[[id]])) return(cache[[id]])
    x <- if (!is.null(sheet)) openxlsx::read.xlsx(f, sheet = sheet, startRow = startRow)
      else if (grepl("\\.xlsx?$", f, ignore.case = TRUE)) readxl::read_excel(f, col_types = "text", .name_repair = "minimal")
      else readr::read_csv(f, show_col_types = FALSE, progress = FALSE, col_types = readr::cols(.default = "c"), name_repair = "minimal")
    x <- as.data.frame(x, check.names = FALSE); assign(id, x, cache); x
  }
  pick <- function(nms, sel) unlist(lapply(sel, function(s) { i <- which(nms == s); if (!length(i)) i <- which(startsWith(nms, s)); i[seq_len(min(1, length(i)))] }))
  out <- list()
  for (i in seq_len(nrow(reg))) {
    r <- reg[i]; yy <- as.integer(strsplit(r$years, ";", fixed = TRUE)[[1]]); sel <- strsplit(r$select, ";", fixed = TRUE)[[1]]
    res <- tryCatch({
      long <- switch(r$format,
        wide_year = {
          x <- read_any(r$file); ck <- ckey(sub(" County$", "", x$organisationunitname))
          data.table::rbindlist(lapply(yy, function(y) { j <- which(names(x) %in% paste(sel, y)); if (!length(j)) return(NULL)
            data.table::data.table(ck = ck, year = y, v = rowSums(sapply(j, function(k) num(x[[k]])), na.rm = TRUE)) }))
        },
        rows = {
          x <- read_any(r$file)
          ycol <- intersect(c("periodid", "year", "periodname"), names(x))[1]; ccol <- intersect(c("organisationunitname", "county"), names(x))[1]
          j <- pick(names(x), sel); if (!length(j)) stop("column not found")
          data.table::data.table(ck = ckey(sub(" County$", "", x[[ccol]])), year = as.integer(num(x[[ycol]])),
                                 v = rowSums(sapply(j, function(k) num(x[[k]])), na.rm = TRUE))
        },
        sha16 = {
          x <- read_any(r$file, "All (long format)")
          x <- x[x$Intervention.code %in% sel, ]
          data.table::data.table(ck = ckey(x$County), year = as.integer(x$Year), v = num(x$Unique.beneficiaries))
        },
        sha19 = {
          x <- read_any(r$file, "County-Year-Gender-Age", 4)
          x <- x[grepl(r$select, x$Intervention), ]
          data.table::data.table(ck = ckey(x$County), year = as.integer(x$Year), v = num(x$Unique.beneficiaries))
        })
      long <- long[!is.na(ck) & year %in% yy & is.finite(v)]
      long <- long[, .(v = sum(v)), by = .(ck, year)][v > 0]
      long[, .(v = mean(v)), by = ck]
    }, error = function(e) { message("   floor source skipped (", r$label, "): ", conditionMessage(e)); NULL })
    if (is.null(res) || !nrow(res)) next
    out[[r$label]] <- list(codes = strsplit(r$codes, ";", fixed = TRUE)[[1]], value = setNames(round(res$v), res$ck),
                           source = r$label, definition = r$definition, years = r$years, file = r$file)
  }
  out
}
