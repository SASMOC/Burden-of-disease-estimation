## DVS Epidemiological Bulletins
suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
  library(lubridate)
  library(readxl)
  library(readr)
  library(zoo)
  library(scales)
  library(patchwork)
  library(ggrepel)
  library(rmarkdown)
  library(officedown)
  library(officer)
  library(ISOweek)
  library(pagedown)
})

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || is.na(a)) b else a

setwd("~/downloads/data 2")


#########
CONFIG <- list(
  data_dir = ".",
  
  kabs_file = "reports_2026-08-18.xls",   #KABS/LIMS
  
  amr_files = list.files(
    ".",
    pattern = "Statistics_FullReport.*\\.(xls|xlsx|csv)$",
    full.names = TRUE,
    recursive = TRUE
  ),
  
  pop_lookup_file = "county_population.csv",
  
  shapefile_path       = "~/Downloads/Kenya_Wards 2/kenya_wards.shp",
  shapefile_county_col = "COUNTY_NAM",
  
  output_dir  = "output/",
  report_date = as.Date("2026-08-18")
)

dir.create(CONFIG$output_dir, showWarnings = FALSE, recursive = TRUE)

#####
##Priority diseases
PRIORITY <- list(
  ASF         = "African Swine Fever (ASF)",
  CCPP        = "Contagious Caprine Pleuropneumonia (CCPP)",
  CBPP        = "Contagious Bovine Pleuropneumonia (CBPP)",
  LSD         = "Lumpy Skin Disease (LSD)",
  FMD         = "Foot and Mouth Disease (FMD)",
  NCD         = "Newcastle Disease (NCD)",
  Rabies      = "Rabies",
  PPR         = "Peste des Petit Ruminants (PPR)",
  Anthrax     = "Anthrax",
  ECF         = "East Coast Fever(ECF)",
  bTB         = "Tuberculosis",
  SGP         = c("Sheep Pox", "Goat Pox"),
  Brucellosis = "Brucellosis",
  RVF         = "Rift Valley Fever (RVF)"
)

FULLNAME <- c(
  ASF = "African Swine Fever",
  CCPP = "Contagious Caprine Pleuropneumonia",
  CBPP = "Contagious Bovine Pleuropneumonia",
  LSD = "Lumpy Skin Disease",
  FMD = "Foot & Mouth Disease",
  NCD = "Newcastle Disease",
  Rabies = "Rabies",
  PPR = "Peste des Petits Ruminants",
  Anthrax = "Anthrax",
  ECF = "East Coast Fever",
  bTB = "Bovine Tuberculosis",
  SGP = "Sheep & Goat Pox",
  Brucellosis = "Brucellosis",
  RVF = "Rift Valley Fever"
)

SPECIES_VALUE_KES <- c(
  Cattle = 45000, Goats = 6500, Sheep = 6000, Camel = 75000,
  Pigs = 16000, Chicken = 700, Donkey = 18000, Dogs = 0, Cats = 0
)
MORBIDITY_FRACTION <- 0.18

#######
##Pallette
DVS <- list(
  ink = "#182A22", ink_soft = "#4B5B53",
  green = "#1F6E43", green_d = "#123D26",
  rust = "#B5482E", rust_d = "#7E2F1C",
  gold = "#C08A2E", steel = "#3C5A73",
  paper = "#F1F0E7", paper2 = "#E8E6D8",
  line = "#D8D5C4", line_d = "#B9B6A2",
  white = "#FFFDF8",
  seq_pal = c("#EAE7D6", "#CFD9C4", "#9FBF9B", "#5E9E76", "#1F6E43", "#123D26"),
  hot_pal = c("#F4C9A6", "#E8925B", "#D2612F", "#B5482E", "#7E2F1C"),
  other_pal = c("#8FA6B8", "#B0BFC9", "#6E8A9E", "#C7CFD3", "#597689", "#9DB0BC", "#455E6E")
)

theme_dvs <- function(base_size = 10) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = DVS$ink),
      plot.title = ggplot2::element_text(face = "bold", size = base_size * 1.05, colour = DVS$ink),
      plot.subtitle = ggplot2::element_text(size = base_size * 0.8, colour = DVS$ink_soft),
      panel.grid = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(size = base_size * 0.8, face = "bold", colour = DVS$ink),
      axis.ticks = ggplot2::element_blank(),
      legend.position = "bottom",
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA)
    )
}

message("Config loaded. Priority diseases: ", length(PRIORITY))

#######
##Data

load_kabs <- function(path = CONFIG$kabs_file,
                      col_map = c(
                        date = "Date of Report",
                        county = "County",
                        sub_county = "Sub-County",
                        ward = "Ward",
                        species = "Species Affected",
                        disease = "Disease/Condition",
                        sick = "Number Sick / Bitten",
                        dead = "Number Dead",
                        at_risk = "Number at Risk",
                        production_system = "Production System"
                      )) {
  ext <- tolower(tools::file_ext(path))
  raw <- if (ext %in% c("xlsx", "xls")) {
    readxl::read_excel(path, sheet = 1)
  } else {
    readr::read_csv(path, show_col_types = FALSE)
  }
  
  names(raw) <- names(raw) %>%
    stringr::str_replace_all("\\s+", " ") %>%
    stringr::str_trim()
  
  inv_map <- setNames(names(col_map), tolower(unname(col_map)))
  raw_names_lower <- tolower(names(raw))
  for (i in seq_along(raw_names_lower)) {
    key <- raw_names_lower[i]
    if (key %in% names(inv_map)) {
      names(raw)[i] <- inv_map[[key]]
    }
  }
  
  required <- c("date", "county", "disease", "sick", "dead")
  missing <- setdiff(required, names(raw))
  if (length(missing) > 0) {
    stop(
      "KABS file is missing required columns after renaming: ",
      paste(missing, collapse = ", "),
      "\n\nActual columns in file:\n  ",
      paste(names(raw), collapse = ", "),
      call. = FALSE
    )
  }
  
  if (!"at_risk" %in% names(raw)) raw$at_risk <- 0
  if (!"lon" %in% names(raw)) raw$lon <- NA_real_
  if (!"lat" %in% names(raw)) raw$lat <- NA_real_
  if (!"ward" %in% names(raw)) raw$ward <- NA_character_
  if (!"species" %in% names(raw)) raw$species <- NA_character_
  if (!"sub_county" %in% names(raw)) raw$sub_county <- NA_character_
  if (!"production_system" %in% names(raw)) raw$production_system <- NA_character_
  
  raw %>%
    dplyr::mutate(
      date    = as.Date(date),
      sick    = tidyr::replace_na(suppressWarnings(as.numeric(sick)), 0),
      dead    = tidyr::replace_na(suppressWarnings(as.numeric(dead)), 0),
      at_risk = tidyr::replace_na(suppressWarnings(as.numeric(at_risk)), 0),
      county  = stringr::str_squish(stringr::str_to_title(as.character(county))),
      ward    = stringr::str_squish(as.character(ward)),
      species = stringr::str_squish(as.character(species)),
      disease = stringr::str_squish(as.character(disease))
    ) %>%
    dplyr::filter(!is.na(date), !is.na(county), county != "") %>%
    clean_gps() %>%
    add_epi_periods()
}

clean_gps <- function(df, kenya_lon = c(33.5, 42.0), kenya_lat = c(-5.0, 5.6)) {
  in_lon <- function(v) v >= kenya_lon[1] & v <= kenya_lon[2]
  in_lat <- function(v) v >= kenya_lat[1] & v <= kenya_lat[2]
  df %>%
    dplyr::mutate(
      lon_num = suppressWarnings(as.numeric(lon)),
      lat_num = suppressWarnings(as.numeric(lat)),
      swapped = in_lon(lat_num) & in_lat(lon_num) & !(in_lon(lon_num) & in_lat(lat_num)),
      lon_clean = dplyr::case_when(
        in_lon(lon_num) & in_lat(lat_num) ~ lon_num,
        swapped ~ lat_num,
        TRUE ~ NA_real_
      ),
      lat_clean = dplyr::case_when(
        in_lon(lon_num) & in_lat(lat_num) ~ lat_num,
        swapped ~ lon_num,
        TRUE ~ NA_real_
      ),
      geotagged = !is.na(lon_clean) & !is.na(lat_clean)
    ) %>%
    dplyr::select(-lon_num, -lat_num)
}

add_epi_periods <- function(df) {
  df %>% mutate(
    epi_year   = isoyear(date),
    epi_week   = isoweek(date),
    cal_year   = year(date),
    cal_month  = month(date),
    pkey_week  = sprintf("%d-%02d", epi_year, epi_week),
    pkey_month = sprintf("%d-%02d", cal_year, cal_month)
  )
}

load_amr <- function(paths = CONFIG$amr_files) {
  if (length(paths) == 0) {
    warning("No AMR files found (CONFIG$amr_files is empty) -- AMR section will be skipped.")
    return(tibble())
  }
  read_one <- function(p) {
    ext <- tolower(tools::file_ext(p))
    raw <- if (ext %in% c("xls", "xlsx")) {
      readxl::read_excel(p, sheet = 1)
    } else {
      readr::read_csv(p, show_col_types = FALSE)
    }
    yr <- str_extract(basename(p), "(19|20)\\d{2}") %>% as.integer()
    if (is.na(yr)) {
      yr2 <- str_extract(basename(p), "(?<=_)\\d{2}(?=\\.)")
      yr <- if (!is.na(yr2)) 2000 + as.integer(yr2) else NA_integer_
    }
    raw %>% mutate(.file = basename(p), .file_year = yr)
  }
  raw_all <- map_dfr(paths, read_one)
  
  raw_all %>%
    rename_with(~ "organism",    matches("^SPECIES$", ignore.case = TRUE)) %>%
    rename_with(~ "test",        matches("^TEST$", ignore.case = TRUE)) %>%
    rename_with(~ "antibiotic",  matches("SPECIFIC TEST", ignore.case = TRUE)) %>%
    rename_with(~ "disease_ctx", matches("^DISEASE$", ignore.case = TRUE)) %>%
    rename_with(~ "county",      matches("^COUNTY$", ignore.case = TRUE)) %>%
    rename_with(~ "result",      matches("RESULT SENTENCE", ignore.case = TRUE)) %>%
    filter(str_detect(coalesce(test, ""), "Antibiogram")) %>%
    mutate(
      organism = str_to_upper(str_squish(organism)),
      zone_mm  = str_extract(result, "\\d+") %>% as.integer(),
      county   = str_to_upper(str_squish(county))
    ) %>%
    filter(!is.na(organism), organism != "", organism != "BOVINE", !is.na(zone_mm))
}

load_shapefile <- function(path = CONFIG$shapefile_path,
                           county_col = CONFIG$shapefile_county_col) {
  shp <- sf::st_read(path, quiet = TRUE)
  if (!county_col %in% names(shp)) {
    stop(sprintf(
      "Column '%s' not found in shapefile. Available columns: %s",
      county_col, paste(names(shp), collapse = ", ")
    ))
  }
  shp %>%
    rename(county_raw = !!county_col) %>%
    mutate(county = str_squish(str_to_title(county_raw))) %>%
    st_transform(4326)
}

load_population <- function(path = CONFIG$pop_lookup_file, shp) {
  if (file.exists(path)) {
    read_csv(path, show_col_types = FALSE) %>%
      mutate(county = str_squish(str_to_title(county)))
  } else {
    message("No population lookup found at '", path, "' -using illustrative placeholder figures.")
    illustrative <- tibble::tribble(
      ~county, ~pop,
      "Turkana", 2450000, "Marsabit", 2200000, "Mandera", 2100000, "Wajir", 2050000, "Garissa", 1700000,
      "Narok", 1850000, "Kajiado", 1600000, "West Pokot", 1150000, "Baringo", 1300000, "Samburu", 1250000,
      "Isiolo", 950000, "Kitui", 1400000, "Machakos", 1150000, "Makueni", 1200000, "Taita Taveta", 650000,
      "Tana River", 900000, "Kwale", 700000, "Kilifi", 800000, "Laikipia", 700000, "Nakuru", 1050000,
      "Uasin Gishu", 600000, "Trans Nzoia", 520000, "Elgeyo Marakwet", 480000, "Nandi", 500000,
      "Bomet", 480000, "Kericho", 460000, "Nyandarua", 470000, "Nyeri", 420000, "Meru", 780000,
      "Tharaka Nithi", 380000, "Embu", 390000, "Kirinyaga", 260000, "Murang'a", 330000, "Kiambu", 360000,
      "Bungoma", 540000, "Busia", 420000, "Siaya", 400000, "Kakamega", 500000, "Vihiga", 210000,
      "Homa Bay", 460000, "Migori", 430000, "Kisii", 300000, "Nyamira", 220000, "Kisumu", 330000,
      "Mombasa", 60000, "Nairobi", 90000, "Lamu", 260000
    )
    all_counties <- tibble(county = shp$county)
    left_join(all_counties, illustrative, by = "county") %>%
      mutate(pop = replace_na(pop, median(illustrative$pop, na.rm = TRUE)))
  }
}

load_all_data <- function() {
  out <- list(
    kabs = load_kabs(),
    amr  = load_amr(),
    shp  = load_shapefile(),
    pop  = NULL
  )
  out$pop <- load_population(shp = out$shp)
  message(sprintf(
    "Loaded: %d KABS records, %d AMR antibiogram tests, %d shapefile polygons, %d population rows",
    nrow(out$kabs), nrow(out$amr), nrow(out$shp), nrow(out$pop)
  ))
  out
}

####
##ANALYSIS

seasonal_weekly_series <- function(kabs, disease_names = NULL, ref_date, n_periods = 12,
                                   window = 1, value_col = c("sick", "n")) {
  value_col <- match.arg(value_col)
  df <- kabs
  if (!is.null(disease_names)) df <- df %>% filter(disease %in% disease_names)
  
  weekly <- df %>%
    group_by(epi_year, epi_week) %>%
    summarise(value = if (value_col == "sick") sum(sick) else n(), .groups = "drop") %>%
    mutate(date_anchor = ISOweek::ISOweek2date(sprintf("%d-W%02d-1", epi_year, epi_week)))
  
  ref_iso  <- ISOweek::date2ISOweek(ref_date)
  ref_year <- as.integer(str_sub(ref_iso, 1, 4))
  ref_week <- as.integer(str_sub(ref_iso, 7, 8))
  
  all_weeks <- weekly %>% arrange(date_anchor) %>% distinct(epi_year, epi_week, .keep_all = TRUE)
  target_idx <- which(all_weeks$epi_year == ref_year & all_weeks$epi_week == ref_week)
  if (length(target_idx) == 0) target_idx <- nrow(all_weeks)
  idx_range <- max(1, target_idx - n_periods + 1):target_idx
  window_weeks <- all_weeks[idx_range, ]
  
  full_grid <- tibble(epi_year = window_weeks$epi_year, epi_week = window_weeks$epi_week) %>%
    left_join(weekly %>% select(epi_year, epi_week, value), by = c("epi_year", "epi_week")) %>%
    mutate(value = replace_na(value, 0))
  
  compute_seasonal_widen <- function(weekly, y, w, window) {
    if (window > 4) return(tibble(mean = 0, sd = 0, threshold = 0, n_hist = 0))
    wk_range <- ((w - window - 1):(w + window - 1)) %% 52 + 1
    pool <- weekly %>% filter(epi_week %in% wk_range, !(epi_year == y & epi_week == w))
    vals <- pool$value
    if (length(vals) < 3) return(compute_seasonal_widen(weekly, y, w, window + 1))
    tibble(mean = mean(vals), sd = sd(vals), threshold = mean(vals) + 2 * sd(vals), n_hist = length(vals))
  }
  
  compute_seasonal <- function(y, w) {
    wk_range <- ((w - window - 1):(w + window - 1)) %% 52 + 1
    pool <- weekly %>% filter(epi_week %in% wk_range, !(epi_year == y & epi_week == w))
    vals <- pool$value
    if (length(vals) < 3) return(compute_seasonal_widen(weekly, y, w, window + 1))
    tibble(mean = mean(vals), sd = sd(vals), threshold = mean(vals) + 2 * sd(vals), n_hist = length(vals))
  }
  
  full_grid %>%
    rowwise() %>%
    mutate(compute_seasonal(epi_year, epi_week)) %>%
    ungroup() %>%
    mutate(
      label = sprintf("W%d", epi_week),
      is_current = row_number() == n(),
      period_key = sprintf("%d-%02d", epi_year, epi_week)
    )
}

seasonal_monthly_series <- function(kabs, disease_names = NULL, ref_date, n_periods = 12,
                                    value_col = c("sick", "n")) {
  value_col <- match.arg(value_col)
  df <- kabs
  if (!is.null(disease_names)) df <- df %>% filter(disease %in% disease_names)
  
  monthly <- df %>%
    group_by(cal_year, cal_month) %>%
    summarise(value = if (value_col == "sick") sum(sick) else n(), .groups = "drop") %>%
    mutate(date_anchor = as.Date(sprintf("%d-%02d-01", cal_year, cal_month)))
  
  ref_year  <- year(ref_date)
  ref_month <- month(ref_date)
  all_months <- monthly %>% arrange(date_anchor) %>% distinct(cal_year, cal_month, .keep_all = TRUE)
  target_idx <- which(all_months$cal_year == ref_year & all_months$cal_month == ref_month)
  if (length(target_idx) == 0) target_idx <- nrow(all_months)
  idx_range <- max(1, target_idx - n_periods + 1):target_idx
  window_months <- all_months[idx_range, ]
  
  full_grid <- tibble(cal_year = window_months$cal_year, cal_month = window_months$cal_month) %>%
    left_join(monthly %>% select(cal_year, cal_month, value), by = c("cal_year", "cal_month")) %>%
    mutate(value = replace_na(value, 0))
  
  compute_seasonal_m <- function(y, m) {
    pool <- monthly %>% filter(cal_month == m, cal_year != y)
    vals <- pool$value
    if (length(vals) == 0) return(tibble(mean = 0, sd = 0, threshold = 0, n_hist = 0))
    tibble(mean = mean(vals), sd = sd(vals), threshold = mean(vals) + 2 * sd(vals), n_hist = length(vals))
  }
  
  month_abb_local <- month.abb
  full_grid %>%
    rowwise() %>%
    mutate(compute_seasonal_m(cal_year, cal_month)) %>%
    ungroup() %>%
    mutate(
      label = month_abb_local[cal_month],
      is_current = row_number() == n(),
      period_key = sprintf("%d-%02d", cal_year, cal_month)
    )
}

outbreak_drivers <- function(kabs, period_key, resolution = c("week", "month"), n = 2) {
  resolution <- match.arg(resolution)
  parts <- as.integer(str_split(period_key, "-")[[1]])
  if (resolution == "week") {
    df <- kabs %>% filter(epi_year == parts[1], epi_week == parts[2])
  } else {
    df <- kabs %>% filter(cal_year == parts[1], cal_month == parts[2])
  }
  df %>%
    group_by(disease) %>%
    summarise(sick = sum(sick), .groups = "drop") %>%
    filter(sick > 0) %>%
    arrange(desc(sick)) %>%
    slice_head(n = n)
}

disease_prevalence <- function(kabs, pop, disease_names = NULL, period_start, ref_date) {
  df <- kabs %>% filter(date >= period_start, date <= ref_date)
  if (!is.null(disease_names)) df <- df %>% filter(disease %in% disease_names)
  df %>%
    count(county, name = "cases") %>%
    right_join(pop, by = "county") %>%
    mutate(
      cases = replace_na(cases, 0),
      prevalence = if_else(pop > 0, cases / pop * 1e5, 0)
    )
}

case_count_hotspots <- function(kabs, disease_names = NULL, period_start, ref_date, threshold) {
  df <- kabs %>% filter(date >= period_start, date <= ref_date)
  if (!is.null(disease_names)) df <- df %>% filter(disease %in% disease_names)
  counties <- sort(unique(kabs$county))
  cur <- df %>% count(county, name = "current")
  tibble(county = counties) %>%
    left_join(cur, by = "county") %>%
    mutate(
      current = replace_na(current, 0),
      is_hotspot = current >= threshold
    )
}

hotspot_threshold <- function(kabs, disease_names, period_start, ref_date, min_threshold = 2) {
  counts <- kabs %>%
    filter(disease %in% disease_names, date >= period_start, date <= ref_date) %>%
    count(county) %>%
    filter(n > 0) %>%
    pull(n)
  if (length(counts) == 0) return(min_threshold)
  max(min_threshold, round(quantile(counts, 0.80, names = FALSE)))
}

top_wards_prevalence <- function(kabs, disease_names, period_start, ref_date, n = 10) {
  kabs %>%
    filter(
      disease %in% disease_names, date >= period_start, date <= ref_date,
      !is.na(ward), ward != ""
    ) %>%
    count(ward, county, name = "n", sort = TRUE) %>%
    slice_head(n = n)
}

top_wards_hotspot <- function(kabs, disease_names, period_start, ref_date, hz, n = 10) {
  hotspot_counties <- hz %>% filter(is_hotspot) %>% pull(county)
  kabs %>%
    filter(
      disease %in% disease_names, date >= period_start, date <= ref_date,
      county %in% hotspot_counties, !is.na(ward), ward != ""
    ) %>%
    count(ward, county, name = "n", sort = TRUE) %>%
    slice_head(n = n)
}

econ_species_table <- function(kabs, period_start, ref_date, disease_names = NULL) {
  df <- kabs %>% filter(date >= period_start, date <= ref_date)
  if (!is.null(disease_names)) df <- df %>% filter(disease %in% disease_names)
  df %>%
    group_by(species) %>%
    summarise(sick = sum(sick), dead = sum(dead), .groups = "drop") %>%
    mutate(
      unit_value = if_else(
        species %in% names(SPECIES_VALUE_KES),
        unname(SPECIES_VALUE_KES[species]),
        5000
      ),
      mortality_loss = dead * unit_value,
      morbidity_loss = sick * unit_value * MORBIDITY_FRACTION,
      total_loss = mortality_loss + morbidity_loss
    )
}

econ_by_disease <- function(kabs, period_start, ref_date, top_other = 6) {
  priority_names <- unlist(PRIORITY)
  rows <- map_dfr(names(PRIORITY), function(code) {
    tab <- econ_species_table(kabs, period_start, ref_date, PRIORITY[[code]])
    tibble(code = code, total = sum(tab$total_loss), sick = sum(tab$sick), dead = sum(tab$dead))
  })
  other_df <- kabs %>%
    filter(date >= period_start, date <= ref_date, !(disease %in% priority_names))
  other_by_disease <- other_df %>%
    distinct(disease) %>%
    pull(disease) %>%
    map_dfr(function(dz) {
      tab <- econ_species_table(other_df %>% filter(disease == dz), period_start, ref_date)
      tibble(disease = dz, total = sum(tab$total_loss))
    }) %>%
    arrange(desc(total))
  top_seg <- other_by_disease %>% slice_head(n = top_other)
  rest_total <- sum(other_by_disease$total) - sum(top_seg$total)
  other_segments <- bind_rows(
    top_seg,
    if (rest_total > 0) tibble(disease = "All other conditions", total = rest_total)
  )
  list(
    by_disease = rows,
    other_segments = other_segments,
    other_total = sum(other_by_disease$total)
  )
}

amr_summary <- function(amr, top_n = 10) {
  amr <- amr %>% filter(!is.na(zone_mm))
  resist_rate <- function(df) {
    n <- nrow(df)
    if (n == 0) return(tibble(n = 0, pct = 0))
    tibble(n = n, pct = mean(df$zone_mm <= 6) * 100)
  }
  top_orgs <- amr %>% count(organism, sort = TRUE) %>% slice_head(n = top_n) %>% pull(organism)
  top_abx <- amr %>%
    filter(!is.na(antibiotic), antibiotic != "") %>%
    count(antibiotic, sort = TRUE) %>%
    slice_head(n = top_n) %>%
    pull(antibiotic)
  
  org_tab <- map_dfr(top_orgs, ~ bind_cols(organism = .x, resist_rate(amr %>% filter(organism == .x))))
  abx_tab <- map_dfr(top_abx,  ~ bind_cols(antibiotic = .x, resist_rate(amr %>% filter(antibiotic == .x))))
  
  by_year <- amr %>%
    filter(!is.na(.file_year)) %>%
    group_by(.file_year) %>%
    summarise(n = n(), pct = mean(zone_mm <= 6) * 100, .groups = "drop") %>%
    rename(year = .file_year)
  
  combo <- amr %>%
    filter(!is.na(antibiotic), antibiotic != "") %>%
    group_by(organism, antibiotic) %>%
    summarise(n = n(), pct = mean(zone_mm <= 6) * 100, .groups = "drop") %>%
    filter(n >= 30) %>%
    arrange(desc(pct))
  
  disease_ctx <- amr %>% count(disease_ctx, sort = TRUE)
  mastitis_pct <- 100 * (disease_ctx %>% filter(disease_ctx == "Mastitis") %>% pull(n) %>% sum()) /
    sum(disease_ctx$n)
  
  list(
    total_tests = nrow(amr),
    top_organisms = org_tab,
    top_antibiotics = abx_tab,
    by_year = by_year,
    worst_combo = combo %>% slice_head(n = 1),
    mastitis_pct = mastitis_pct,
    top_counties = amr %>% count(county, sort = TRUE) %>% slice_head(n = 3)
  )
}

reporting_completeness <- function(kabs, ref_date, n_weeks = 4) {
  counties <- sort(unique(kabs$county))
  N <- length(counties)
  ref_iso  <- ISOweek::date2ISOweek(ref_date)
  ref_year <- as.integer(str_sub(ref_iso, 1, 4))
  ref_week <- as.integer(str_sub(ref_iso, 7, 8))
  all_weeks <- kabs %>%
    distinct(epi_year, epi_week) %>%
    mutate(date_anchor = ISOweek::ISOweek2date(sprintf("%d-W%02d-1", epi_year, epi_week))) %>%
    arrange(date_anchor)
  target_idx <- which(all_weeks$epi_year == ref_year & all_weeks$epi_week == ref_week)
  if (length(target_idx) == 0) target_idx <- nrow(all_weeks)
  idx_range <- max(1, target_idx - n_weeks + 1):target_idx
  weeks_in_scope <- all_weeks[idx_range, c("epi_year", "epi_week")]
  
  reported <- kabs %>%
    semi_join(weeks_in_scope, by = c("epi_year", "epi_week")) %>%
    distinct(county, epi_year, epi_week)
  
  per_county <- tibble(county = counties) %>%
    left_join(reported %>% count(county, name = "weeks_reported"), by = "county") %>%
    mutate(
      weeks_reported = replace_na(weeks_reported, 0),
      weeks_total = nrow(weeks_in_scope),
      pct = weeks_reported / weeks_total * 100
    ) %>%
    arrange(desc(weeks_reported))
  
  list(
    pct_overall = sum(per_county$weeks_reported) / (N * nrow(weeks_in_scope)) * 100,
    n_counties = N,
    n_weeks = nrow(weeks_in_scope),
    per_county = per_county
  )
}

######
##Plots

plot_twin_map <- function(shp, prevalence, hotspot, points_df,
                          title_left = "Prevalence",
                          title_right = "Current cases & hotspots",
                          label_top_n = 5) {
  left_sf  <- shp %>% left_join(prevalence, by = "county")
  right_sf <- shp %>% left_join(hotspot, by = "county")
  
  p_left <- ggplot(left_sf) +
    geom_sf(aes(fill = prevalence), colour = "white", linewidth = 0.2) +
    scale_fill_gradientn(colours = DVS$seq_pal, trans = "sqrt", name = "cases /\n100k livestock") +
    labs(title = title_left) +
    theme_void(base_size = 9) +
    theme(
      plot.title = element_text(face = "bold", size = 10, colour = DVS$ink),
      legend.position = "bottom",
      legend.key.height = unit(2.5, "mm"),
      legend.text = element_text(size = 6)
    )
  
  top_hot <- hotspot %>% filter(is_hotspot) %>% slice_max(current, n = label_top_n, with_ties = FALSE)
  centroids <- suppressWarnings(st_centroid(right_sf))
  pts_sf <- points_df %>%
    filter(!is.na(lon_clean), !is.na(lat_clean)) %>%
    st_as_sf(coords = c("lon_clean", "lat_clean"), crs = st_crs(shp))
  
  p_right <- ggplot(right_sf) +
    geom_sf(aes(fill = if_else(is_hotspot, current, NA_integer_)), colour = "white", linewidth = 0.2) +
    scale_fill_gradientn(colours = DVS$hot_pal, na.value = "#F6F4EA", name = "cases\n(hotspot only)") +
    { if (nrow(pts_sf) > 0) geom_sf(data = pts_sf, colour = DVS$rust, alpha = 0.5, size = 0.5) } +
    { if (nrow(top_hot) > 0) {
      ggrepel::geom_label_repel(
        data = centroids %>% semi_join(top_hot, by = "county"),
        aes(label = sprintf("%s: %d cases", county, current), geometry = geometry),
        stat = "sf_coordinates", size = 2.3, fontface = "bold", colour = DVS$ink,
        fill = alpha("white", 0.75), label.size = 0, seed = 1
      )
    }
    } +
    labs(
      title = title_right,
      caption = sprintf(
        "%d/%d reports geotagged · hotspot = current case count at or above a disease-specific threshold, not a comparison to history",
        sum(!is.na(points_df$lon_clean)), nrow(points_df)
      )
    ) +
    theme_void(base_size = 9) +
    theme(
      plot.title = element_text(face = "bold", size = 10, colour = DVS$ink),
      plot.caption = element_text(size = 6, colour = DVS$ink_soft),
      legend.position = "bottom",
      legend.key.height = unit(2.5, "mm"),
      legend.text = element_text(size = 6)
    )
  
  p_left + p_right + patchwork::plot_layout(ncol = 2)
}

plot_epi_curve_seasonal <- function(series, y_label = "Sick animals (n)") {
  if (!"drivers" %in% names(series)) series$drivers <- vector("list", nrow(series))
  series <- series %>%
    mutate(
      breach = value > threshold & threshold > 0,
      bar_fill = case_when(
        breach ~ DVS$rust,
        is_current ~ DVS$gold,
        TRUE ~ DVS$green
      ),
      idx = row_number(),
      driver_label = map_chr(drivers, function(d) {
        if (is.null(d) || nrow(d) == 0) return(NA_character_)
        dz <- d$disease[1]
        code <- names(PRIORITY)[map_lgl(PRIORITY, ~ dz %in% .x)]
        if (length(code) > 0) code[1] else str_trunc(dz, 16)
      })
    )
  
  ymax <- max(series$value, series$threshold, na.rm = TRUE) * 1.15
  
  ggplot(series, aes(x = fct_inorder(label), y = value)) +
    geom_col(aes(fill = I(bar_fill)), width = 0.62) +
    geom_line(aes(y = mean, group = 1), colour = DVS$rust_d, linewidth = 0.8) +
    geom_line(aes(y = threshold, group = 1), colour = DVS$rust, linewidth = 0.5, linetype = "42") +
    geom_text(aes(label = comma(value)), vjust = -0.6, size = 2.7, fontface = "bold", colour = DVS$ink) +
    geom_point(
      data = ~ filter(.x, breach), aes(y = value),
      shape = 25, size = 2.6, fill = DVS$rust_d, colour = DVS$rust_d
    ) +
    ggrepel::geom_text_repel(
      data = ~ filter(.x, breach, !is.na(driver_label)),
      aes(y = value, label = driver_label),
      colour = DVS$rust_d, fontface = "bold", size = 2.4,
      nudge_y = ymax * 0.08, direction = "y",
      segment.size = 0.2, min.segment.length = 0
    ) +
    scale_y_continuous(
      trans = scales::pseudo_log_trans(sigma = 1, base = 10),
      expand = expansion(mult = c(0, 0.3)),
      limits = c(0, NA)
    ) +
    labs(
      y = y_label,
      subtitle = "solid line = seasonal mean (own calendar-period baseline per bar)  |  dashed = seasonal outbreak threshold (mean+2SD)  |  ▼ = outbreak, labelled with the leading disease"
    ) +
    theme_dvs()
}

attach_drivers <- function(series, kabs, resolution = c("week", "month")) {
  resolution <- match.arg(resolution)
  series %>% mutate(drivers = map(period_key, ~ outbreak_drivers(kabs, .x, resolution)))
}

plot_threshold_bars <- function(rows) {
  rows <- rows %>%
    mutate(
      breach = current > threshold,
      code = fct_rev(fct_inorder(code))
    )
  ggplot(rows, aes(y = code)) +
    geom_col(aes(x = threshold), fill = DVS$paper2, width = 0.6) +
    geom_col(aes(x = sqrt(current), fill = I(if_else(breach, DVS$rust, DVS$green))), width = 0.6) +
    geom_point(aes(x = sqrt(threshold)), shape = 124, size = 5, colour = DVS$ink) +
    geom_text(
      aes(
        x = sqrt(pmax(current, threshold)) * 1.05,
        label = paste0(current, if_else(breach, "  ▲", ""))
      ),
      hjust = 0, size = 3, fontface = "bold",
      colour = if_else(rows$breach, DVS$rust_d, DVS$green_d)
    ) +
    labs(subtitle = "green = within seasonal baseline  |  red = exceeds seasonal outbreak threshold  |  tick = threshold (mean + 2SD)  |  x-axis is square-root scaled") +
    theme_dvs() +
    theme(axis.text.y = element_text(size = 10, face = "bold", colour = DVS$ink))
}

plot_econ_by_disease <- function(by_disease, other_segments) {
  main_rows <- by_disease %>%
    filter(total > 0) %>%
    transmute(name = code, total, group = "single")
  other_total <- sum(other_segments$total)
  other_rows <- other_segments %>%
    transmute(name = "Other diseases", seg = disease, total, group = "stacked")
  
  all_names <- bind_rows(
    main_rows %>% distinct(name, total),
    tibble(name = "Other diseases", total = other_total)
  ) %>%
    arrange(desc(total)) %>%
    pull(name)
  
  p1 <- ggplot(main_rows, aes(x = factor(name, levels = rev(all_names)), y = total)) +
    geom_col(fill = DVS$steel, width = 0.65) +
    geom_text(aes(label = sprintf("KES %.2fM", total / 1e6)), hjust = -0.05, size = 3, colour = DVS$green_d) +
    coord_flip() +
    theme_dvs() +
    theme(axis.text.y = element_text(size = 10, face = "bold"))
  
  p2 <- ggplot(other_rows, aes(x = "Other diseases", y = total, fill = fct_inorder(seg))) +
    geom_col(width = 0.65) +
    scale_fill_manual(values = rep(DVS$other_pal, length.out = nrow(other_rows)), name = NULL) +
    coord_flip() +
    theme_dvs() +
    theme(
      axis.text.y = element_text(size = 10, face = "bold"),
      legend.position = "bottom",
      legend.text = element_text(size = 7)
    )
  
  patchwork::wrap_plots(p1, p2, ncol = 1, heights = c(nrow(main_rows), 3)) +
    patchwork::plot_annotation(
      subtitle = sprintf(
        "Total, this period: KES %.2fM priority diseases + KES %.2fM other diseases",
        sum(main_rows$total) / 1e6, other_total / 1e6
      )
    )
}

plot_amr_bars <- function(rows, name_col) {
  rows <- rows %>%
    mutate(
      name = str_to_title(.data[[name_col]]),
      name = fct_rev(fct_inorder(name)),
      risk = case_when(pct >= 50 ~ DVS$rust, pct >= 25 ~ DVS$gold, TRUE ~ DVS$green)
    )
  ggplot(rows, aes(y = name)) +
    geom_col(aes(x = n), fill = DVS$steel, alpha = 0.28, width = 0.6) +
    geom_col(aes(x = n * pct / 100, fill = I(risk)), width = 0.6) +
    geom_text(
      aes(x = n, label = sprintf("n=%d · %.0f%% resistant*", n, pct)),
      hjust = -0.05, size = 2.8, colour = DVS$ink
    ) +
    labs(caption = "bar length = isolates tested; fill = % with no zone of inhibition (proxy-resistant)*") +
    theme_dvs() +
    theme(axis.text.y = element_text(size = 9.5, face = "bold"))
}

plot_amr_trend <- function(by_year) {
  ggplot(by_year, aes(x = factor(year), y = n)) +
    geom_col(fill = DVS$steel, alpha = 0.5, width = 0.5) +
    geom_text(aes(label = sprintf("n=%d", n)), vjust = -1.6, size = 2.6, colour = DVS$ink_soft) +
    geom_line(aes(y = pct / max(pct) * max(n), group = 1), colour = DVS$rust_d, linewidth = 0.9) +
    geom_point(aes(y = pct / max(pct) * max(n)), colour = DVS$rust_d, size = 2) +
    geom_text(
      aes(y = pct / max(pct) * max(n), label = sprintf("%.0f%%", pct)),
      vjust = -1, size = 2.8, colour = DVS$rust_d, fontface = "bold"
    ) +
    labs(y = "isolates tested (bars)  |  % proxy-resistant (line)") +
    theme_dvs()
}


##Render
##bulletin_core.Rmd and dvs_style.css must be in the same folder as setwd()(or update the input/css paths below).

PERIOD_META <- list(
  weekly  = list(title = "Weekly Bulletin on Priority Animal Diseases", filename = "DVS_Weekly_Bulletin"),
  monthly = list(title = "Monthly Epidemiological Report",              filename = "DVS_Monthly_Report"),
  annual  = list(title = "Annual Epidemiological Bulletin",             filename = "DVS_Annual_Bulletin")
)

render_bulletin <- function(period = c("weekly", "monthly", "annual"),
                            ref_date = CONFIG$report_date,
                            formats = c("html", "docx", "pdf"),
                            out_dir = CONFIG$output_dir) {
  period <- match.arg(period)
  meta <- PERIOD_META[[period]]
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  
  params <- list(
    period = period,
    ref_date = ref_date,
    title = meta$title,
    data_dir = CONFIG$data_dir
  )
  
  results <- list()
  
  if ("html" %in% formats) {
    out_html <- file.path(out_dir, paste0(meta$filename, ".html"))
    rmarkdown::render(
      input = "bulletin_core.Rmd",
      output_format = rmarkdown::html_document(css = "dvs_style.css", toc = FALSE),
      output_file = out_html,
      params = params,
      envir = new.env(),
      quiet = TRUE
    )
    message("Wrote ", out_html)
    results$html <- out_html
  }
  
  if ("docx" %in% formats) {
    out_docx <- file.path(out_dir, paste0(meta$filename, ".docx"))
    ref_docx <- if (file.exists("dvs_reference.docx")) "dvs_reference.docx" else NULL
    rmarkdown::render(
      input = "bulletin_core.Rmd",
      output_format = officedown::rdocx_document(reference_docx = ref_docx),
      output_file = out_docx,
      params = params,
      envir = new.env(),
      quiet = TRUE
    )
    message("Wrote ", out_docx)
    results$docx <- out_docx
  }
  
  if ("pdf" %in% formats) {
    out_pdf <- file.path(out_dir, paste0(meta$filename, ".pdf"))
    html_src <- results$html %||% {
      tmp <- tempfile(fileext = ".html")
      rmarkdown::render(
        input = "bulletin_core.Rmd",
        output_format = rmarkdown::html_document(css = "dvs_style.css", toc = FALSE),
        output_file = tmp,
        params = params,
        envir = new.env(),
        quiet = TRUE
      )
      tmp
    }
    pdf_ok <- requireNamespace("pagedown", quietly = TRUE)
    if (pdf_ok) {
      pagedown::chrome_print(input = html_src, output = out_pdf, timeout = 120)
      message("Wrote ", out_pdf, " (via headless Chrome)")
    } else {
      warning(
        "pagedown not installed / Chrome not found -- falling back to LaTeX pdf_document. ",
        "Install pagedown + Chrome for a PDF that matches the HTML layout: install.packages('pagedown')"
      )
      rmarkdown::render(
        input = "bulletin_core.Rmd",
        output_format = rmarkdown::pdf_document(),
        output_file = out_pdf,
        params = params,
        envir = new.env(),
        quiet = TRUE
      )
      message("Wrote ", out_pdf, " (via LaTeX)")
    }
    results$pdf <- out_pdf
  }
  
  invisible(results)
}

render_all <- function(ref_date = CONFIG$report_date, formats = c("html", "docx", "pdf")) {
  for (p in names(PERIOD_META)) {
    message("\n=== Rendering ", p, " bulletin ===")
    render_bulletin(p, ref_date = ref_date, formats = formats)
  }
  message("\nAll bulletins written to ", CONFIG$output_dir)
}

if (sys.nframe() == 0) {
  render_all()
}

