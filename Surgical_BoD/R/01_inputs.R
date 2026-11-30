# =============================================================================
# 01_inputs.R - mapping, tracker records, population, weights, DWs, county graph
# =============================================================================

read_mapping <- function() {
  map <- read_excel(CFG$workbook, sheet = CFG$sheet, range = cell_cols("A:F")) |>
    setNames(c("intervention", "condition", "icd", "description", "pop_in_need", "target_pop")) |>
    mutate(no = row_number(), .before = 1)
  ranked <- read_excel(CFG$workbook, sheet = CFG$ranked_sheet) |>
    transmute(intervention = intervention_name, specialty, complexity,
              sha_surgeries = number_of_surgeries, sha_episodes = number_of_patient_episodes,
              sha_households = number_of_households)
  map |> left_join(ranked, by = "intervention") |>
    mutate(is_intervention = !is.na(icd) & icd != "N/A")
}

code_list_of <- function(map) {
  map |> filter(is_intervention) |>
    separate_rows(icd, sep = ";") |>
    mutate(icd = str_to_lower(str_trim(icd))) |>
    filter(icd != "") |>
    distinct(no, icd)
}

# Tracker records (2022-2025) whose Final_Code starts with any mapped code.
# Rebuilt from Cache/dfs_df_clean.rds (via master_cleaning.R) when the code list changes.
load_tracker <- function(codes, rebuild = FALSE) {
  f <- file.path(CFG$cache_dir, paste0("tracker_subset", CFG$tag, ".rds"))
  key <- paste(sort(unique(codes)), collapse = ";")
  if (!rebuild && file.exists(f)) {
    x <- readRDS(f)
    if (identical(attr(x, "codes_key"), key)) { cat("  tracker subset from cache:", nrow(x), "records\n"); return(x) }
  }
  cat("  building tracker subset from master_cleaning.R (a few minutes)...\n")
  env <- new.env()
  sys.source("master_cleaning.R", envir = env, chdir = FALSE)
  fac <- env$facilities_df |>
    mutate(keph_level_name = case_when(code == 13939 ~ "Level 6", TRUE ~ keph_level_name),
           code = as.character(code)) |>
    dplyr::select(code, county, sub_county = sub_county_name, keph_level_name, owner_type_name, facility = official_name)
  base <- env$dfs_df |> filter(Year %in% CFG$years, !is.na(Final_Code))
  rm(env); gc()
  uniq <- unique(base$Final_Code)
  hits <- uniq[Reduce(`|`, lapply(unique(codes), function(cd) startsWith(uniq, cd)))]
  x <- base |>
    filter(Final_Code %in% hits) |>
    mutate(`Organisation unit code` = as.character(`Organisation unit code`)) |>
    left_join(fac, by = c("Organisation unit code" = "code")) |>
    transmute(Final_Code, Year, DateTime,
              mode = if_else(`M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown"), "Mortality", "Morbidity"),
              gender = str_to_lower(gender),
              age_group = fix_trk_age(`Age years categorical`),
              county = fix_county_names(county), sub_county, keph_level_name, owner_type_name, facility,
              facility_code = `Organisation unit code`,
              los_days = if_else(is.na(duration_a),
                                 coalesce(duration_b, duration_c, duration_stay_in_hospital), duration_a))
  rm(base); gc()
  attr(x, "codes_key") <- key
  saveRDS(x, f)
  cat("  tracker subset built:", nrow(x), "records\n")
  x
}

# Facility name key for matching SHA providers to the KMHFL master list
fkey <- function(x) {
  x |> str_to_lower() |> str_replace_all("&", " and ") |>
    str_replace_all("sub[- ]?county", "subcounty") |> str_replace_all("health center", "health centre") |>
    str_replace_all("[^a-z0-9]+", " ") |> str_squish()
}

# SHA claims (SHA3.parquet, Mar-Dec 2025, mostly primary care) for the mapped ICD-11
# conditions: where people with these conditions present to SHA-paying facilities.
load_sha_conditions <- function(codes) {
  f <- file.path(CFG$cache_dir, paste0("sha3_conditions", CFG$tag, ".rds"))
  key <- paste(sort(unique(codes)), collapse = ";")
  if (file.exists(f)) { x <- readRDS(f); if (identical(attr(x, "codes_key"), key)) return(x) }
  if (!file.exists(CFG$sha3)) { cat("  SHA3.parquet not found - SHA condition geography skipped\n"); return(NULL) }
  suppressMessages(library(arrow))
  rx <- paste0("^(", paste(str_replace_all(unique(codes), "\\.", "\\\\."), collapse = "|"), ")")
  x <- open_dataset(CFG$sha3) |>
    mutate(icd = tolower(icd_codes)) |>
    filter(str_detect(icd, rx)) |>
    dplyr::select(national_id, icd, admission_date, provider_name, fid, keph_level, ownership,
           county, gender, age, status) |>
    collect()
  fac <- read_excel("Geocodes_AllHealthFacilitiesInKenya.xlsx") |>
    transmute(fk = fkey(official_name), ck = ckey(fix_county_names(county)), sub_county = sub_county_name) |>
    distinct(fk, ck, .keep_all = TRUE)
  x <- x |>
    mutate(county = str_to_title(county), county = fix_county_names(if_else(county == "\\N", NA, county)),
           ck = ckey(county), fk = fkey(provider_name)) |>
    left_join(fac, by = c("fk", "ck")) |> dplyr::select(-fk)
  attr(x, "codes_key") <- key
  saveRDS(x, f)
  cat("  SHA3 condition claims:", nrow(x), "rows,", n_distinct(x$national_id), "patients; sub-county matched for",
      percent(mean(!is.na(x$sub_county)), 0.1), "of rows\n")
  x
}

load_dw_table <- function() {
  f <- file.path(CFG$cache_dir, "gbd_disability_weights.csv")
  if (!file.exists(f)) download.file(CFG$dw_url, f, mode = "wb", method = "libcurl", quiet = TRUE)
  fread(f, encoding = "UTF-8") |>
    setNames(c("sequela", "health_state", "lay_description", "dw_mean", "dw_lower", "dw_upper", "year")) |>
    as_tibble() |>
    mutate(year = as.integer(round(as.numeric(year))),
           across(c(dw_mean, dw_lower, dw_upper), ~ suppressWarnings(as.numeric(.x)))) |>
    filter(year %in% CFG$dw_rounds, !is.na(dw_mean), !str_detect(lay_description, "combined DW")) |>
    mutate(round_rank = match(year, CFG$dw_rounds)) |>
    group_by(health_state) |> slice_min(round_rank, n = 1, with_ties = FALSE) |> ungroup() |>
    mutate(health_state = str_squish(health_state)) |>
    dplyr::select(health_state, lay_description, dw_mean, dw_lower, dw_upper, gbd_round = year)
}

load_inputs <- function(rebuild = FALSE) {
  # project helpers + reference tables (population/LE from the CEMA warehouse)
  source("R/00_setup.R"); source("R/01_helpers.R"); source("R/04_load_reference.R")
  # population + life table come from the CEMA warehouse; keep a local copy and fall back to it if the site is down
  pop_cache <- file.path(CFG$cache_dir, "population_warehouse.csv")
  pop_url <- "https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv"
  ok <- tryCatch({ download.file(pop_url, paste0(pop_cache, ".new"), mode = "wb", quiet = TRUE, method = "libcurl", timeout = 60)
                   file.size(paste0(pop_cache, ".new")) > 100000 }, error = function(e) FALSE, warning = function(w) FALSE)
  if (ok) file.rename(paste0(pop_cache, ".new"), pop_cache) else
    cat("  CEMA warehouse unreachable - using the cached population table from", format(file.mtime(pop_cache)), "\n")
  ref <- load_reference_data(pop_path = pop_cache)

  map   <- if (PROFILE == "package") read_package() else read_mapping()
  codes <- code_list_of(map)
  cat("  interventions:", sum(map$is_intervention), "| distinct ICD-11 codes:", n_distinct(codes$icd), "\n")

  trk <- load_tracker(codes$icd, rebuild) |>
    mutate(age_band = age_band(age_group), ck = ckey(county))

  pop <- ref$population |>
    mutate(age_group = fix_pop_age(age_group), county = fix_county_names(county), ck = ckey(county)) |>
    filter(year_le %in% CFG$years) |>
    distinct(county, ck, sex, age_group, year_le, .keep_all = TRUE) |>
    transmute(county, ck, Year = year_le, gender = str_to_lower(sex), age_group, population, life_expectancy)

  weights <- fread(CFG$weights_csv) |> as_tibble()
  moh718  <- ref$moh_718_rate

  shp <- st_read(CFG$shapefile, quiet = TRUE) |> mutate(ck = ckey(NAME_1), idx = row_number())
  adj <- file.path(CFG$cache_dir, "county_gadm41.adj")
  if (!file.exists(adj)) nb2INLA(adj, poly2nb(shp))
  stopifnot("population counties not in shapefile" = all(unique(pop$ck) %in% shp$ck))
  county_names <- pop |> distinct(ck, county)

  list(map = map, codes = codes, trk = trk, pop = pop, weights = weights, moh718 = moh718,
       shp = shp, adj = adj, county_names = county_names, dw_table = load_dw_table(),
       sha = load_sha_conditions(codes$icd))
}
