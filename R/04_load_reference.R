# =============================================================================
# 04_load_reference.R — Loads shared reference tables
# =============================================================================

load_reference_data <- function(
    facilities_path   = "Geocodes_AllHealthFacilitiesInKenya.xlsx",
    icd11_path        = "icd11_cleaned.xlsx",
    # pop_path          = "~/Library/Mobile Documents/com~apple~CloudDocs/Burden-of-disease-estimation/Life_Expenctancy (1).csv",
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

