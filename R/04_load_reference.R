# =============================================================================
# 04_load_reference.R — Loads shared reference tables
# =============================================================================

# =============================================================================
# KNBS projected population - the ONLY population denominator of the pipeline
# -----------------------------------------------------------------------------
# config/knbs_population_projection.csv: county x sex x year x tracker age group.
#   2019-2025  "population data.rds" (KNBS projections, 0-1 and 1-4 separate). It
#              lacks Taita Taveta under 5: 2019 uses the census, 2020-2025 uses
#              KNBS 0-4 from the kpp2019 package, split with the CEMA 0-1 share.
#   2026-2035  KNBS projections from kpp2019 (0-4 split with the 2025 shares).
# To use a newer KNBS release, replace the CSV.
# =============================================================================
KNBS_POP_CSV <- "config/knbs_population_projection.csv"
KNBS_AGES <- c("0 - 1", "1-4", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44",
               "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80+")
.pkey <- function(x) { k <- tolower(gsub("[^A-Za-z]", "", as.character(x))); k[k == "nairobicity"] <- "nairobi"; k }
.page <- function(a) { a <- trimws(as.character(a)); a[a %in% c("<1", "0-1")] <- "0 - 1"; a[a == "4-Jan"] <- "1-4"
  a[a == "9-May"] <- "5-9"; a[a == "14-Oct"] <- "10-14"; a }

knbs_build_population <- function(cema) {
  library(data.table)
  f <- as.data.table(readRDS("population data.rds"))[, .(ck = .pkey(county), sex = tolower(gender), year = as.integer(year),
                                                         age_group = .page(Age), population = as.numeric(population))]
  e <- new.env(); utils::data("pop1", package = "kpp2019", envir = e)
  k <- as.data.table(e$pop1)[, .(ck = .pkey(county), sex = tolower(as.character(gender)), year = as.integer(as.character(year)),
                                 age5 = as.character(age), k = as.numeric(pop))][sex != "total" & ck != "kenya" & age5 != "All Ages"]
  counties <- unique(f$ck); stopifnot(length(counties) == 47, all(counties %in% k$ck))
  # check that the project file and kpp2019 are the same series (ages 5+)
  chk <- merge(f[!age_group %in% c("0 - 1", "1-4")], k, by.x = c("ck", "sex", "year", "age_group"), by.y = c("ck", "sex", "year", "age5"))
  cat(sprintf("[knbs] project file vs kpp2019, ages 5+, 2020-2025: %d cells compared, %.2f%% differ by more than 1 person\n",
              nrow(chk), 100 * chk[, mean(abs(population - k) > 1)]))
  cm <- as.data.table(cema)[, .(ck = .pkey(county), sex, year = as.integer(year_le), age_group = .page(age_group), population)]
  under5 <- function(d) d[age_group %in% c("0 - 1", "1-4")]
  have <- unique(under5(f)[, .(ck, sex, year)])
  gap <- unique(f[, .(ck, sex, year)])[!have, on = c("ck", "sex", "year")]
  if (nrow(gap)) {
    share <- under5(cm)[gap, on = c("ck", "sex", "year")][, .(age_group, s = population / sum(population)), by = .(ck, sex, year)]
    tot <- merge(gap, k[age5 == "0-4", .(ck, sex, year, t = k)], by = c("ck", "sex", "year"), all.x = TRUE)
    cen <- as.data.table(utils::read.csv("config/census2019_county_age_sex.csv"))[band == "0-4", .(ck = .pkey(County), female = Female, male = Male)]
    cen <- melt(cen, id.vars = "ck", variable.name = "sex", value.name = "c")[, sex := as.character(sex)]
    tot <- merge(tot, cen, by = c("ck", "sex"), all.x = TRUE)[year == 2019, t := c]
    add <- merge(share, tot[, .(ck, sex, year, t)], by = c("ck", "sex", "year"))[, .(ck, sex, year, age_group, population = round(s * t))]
    stopifnot(!anyNA(add$population)); f <- rbind(f, add)
    cat("[knbs] under-5 filled for:", paste(unique(add$ck), collapse = ", "), "\n")
  }
  later <- k[year > max(f$year)]
  s25 <- under5(f[year == max(f$year)])[, .(age_group, s = population / sum(population)), by = .(ck, sex)]
  u <- merge(later[age5 == "0-4", .(ck, sex, year, t = k)], s25, by = c("ck", "sex"), allow.cartesian = TRUE)[, .(ck, sex, year, age_group, population = round(s * t))]
  o <- later[age5 != "0-4", .(ck, sex, year, age_group = age5, population = round(k))]
  out <- rbind(f[, .(ck, sex, year, age_group, population)], u, o)
  stopifnot(all(out$age_group %in% KNBS_AGES), out[, .N, by = .(ck, sex, year)][, all(N == 18)])
  setorder(out, year, ck, sex)
  fwrite(out, KNBS_POP_CSV)
  out
}

knbs_population <- function(cema = NULL) {
  if (file.exists(KNBS_POP_CSV)) return(data.table::fread(KNBS_POP_CSV))
  if (is.null(cema)) stop(KNBS_POP_CSV, " is missing and cannot be built without the CEMA table.")
  knbs_build_population(cema)
}

# Replace every population figure in the CEMA life-expectancy table with KNBS.
# Life expectancy is untouched. The table repeats 80+ once per five-year life
# table row (80-84 ... 100+), so the KNBS 80+ total is divided among those rows.
# Years after the life table reuse its latest life expectancy with KNBS population.
apply_knbs_population <- function(tbl) {
  x <- data.table::as.data.table(tbl)
  kn <- knbs_population(x)
  extra <- setdiff(unique(kn$year), unique(x$year_le))
  extra <- extra[extra > max(x$year_le)]
  if (length(extra)) { last <- x[year_le == max(year_le)]
    x <- rbind(x, data.table::rbindlist(lapply(extra, function(y) data.table::copy(last)[, year_le := y]))) }
  key <- paste(.pkey(x$county), x$sex, x$year_le, .page(x$age_group))
  i <- match(key, paste(kn$ck, kn$sex, kn$year, kn$age_group))
  if (anyNA(i)) stop("KNBS population missing for ", sum(is.na(i)), " life-table rows, e.g. ", key[which(is.na(i))[1]])
  n <- as.vector(table(key)[key])
  x[, population := kn$population[i] / n]
  as.data.frame(x)
}

load_reference_data <- function(
    facilities_path   = "Geocodes_AllHealthFacilitiesInKenya.xlsx",
    icd11_path        = "icd11_cleaned.xlsx",
    # pop_path          = "../Burden-of-disease-estimation/Life_Expenctancy (1).csv",
    pop_path = "https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv" ,
    
    moh718_path       = "MOH 718 reporting rate.csv",
    weightings_path   = "Data for analysis HBTAP/Burden of Disease Analysis - facilityweights.csv"
) {
  
  cat("[04_load_reference] Loading reference data...\n")
  
  # Facilities
  facilities_df <- readxl::read_excel(facilities_path) |>
    mutate(
      keph_level_name = case_when(code == 13939 ~ "Level 6",
                                  TRUE           ~ keph_level_name)
    )
  
  # ICD-11 hierarchy
  icd_11 <- readxl::read_excel(icd11_path) |>
    mutate(Code = str_to_lower(Code))
  
  # Population + life expectancy
  population <- vroom(pop_path, show_col_types = FALSE) |>
    mutate(age_group = case_when(age_group == "<1" ~ "0 - 1",
                                 TRUE              ~ age_group))
  
  # population: always KNBS projections (life expectancy stays from the table above)
  population <- apply_knbs_population(population)

  # MOH 718 reporting rate
  moh_718_rate <- suppressMessages(suppressWarnings(
    vroom(moh718_path, show_col_types = FALSE)
  )) |>
    mutate(county = gsub(" County", "", organisationunitname)) |>
    dplyr::select(
      year   = periodid, county,
      rate   = `MOH 718 Inpatient Morbidity and Mortality - Reporting rate`
    ) |>
    group_by(year) |>
    mutate(rate1 = ifelse(rate == 0 | is.na(rate),
                          rate[county == "Kenya"], rate)) |>
    ungroup() |>
    filter(county != "Kenya")
  
  # Facility weightings
  weightings <- fread(weightings_path)
  
  cat("[04_load_reference] Reference data loaded.\n")
  
  list(
    facilities_df = facilities_df,
    icd_11        = icd_11,
    population    = population,
    moh_718_rate  = moh_718_rate,
    weightings    = weightings,
    pop_lookup    = build_pop_lookup(population)
  )
}

message("[04_load_reference.R] Reference loader ready.")

